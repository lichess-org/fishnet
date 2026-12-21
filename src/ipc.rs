use std::{num::NonZeroU8, time::Duration};

use shakmaty::{
    CastlingMode, Color, Outcome, Position as _, PositionError,
    fen::Fen,
    uci::UciMove,
    variant::{Variant, VariantPosition},
};
use tokio::{sync::oneshot, time::Instant};
use url::Url;

use crate::{
    api::{AnalysisPart, BatchId, PositionIndex, Score, Work},
    assets::EngineFlavor,
    util::grow_with_and_get_mut,
};

#[derive(Debug)]
pub struct Chunk {
    pub work: Work,
    pub deadline: Instant,
    pub variant: Variant,
    pub flavor: EngineFlavor,
    pub positions: Vec<Position>,
}

impl Chunk {
    pub const MAX_POSITIONS: usize = 6;
}

#[derive(Debug, Clone)]
pub struct Position {
    pub work: Work,
    pub position_index: Option<PositionIndex>,
    pub url: Option<Url>,
    pub skip: bool,

    pub root_fen: Fen,
    pub moves: Vec<UciMove>,

    pub outcome: Outcome,
}

impl Position {
    pub fn turn(&self) -> Color {
        self.root_fen.as_setup().turn ^ (self.moves.len() % 2 == 1)
    }

    pub fn board(&self, variant: Variant) -> Option<VariantPosition> {
        let mut pos = VariantPosition::from_setup(
            variant,
            self.root_fen.as_setup().clone(),
            CastlingMode::Chess960,
        )
        .or_else(PositionError::ignore_invalid_ep_square)
        .or_else(PositionError::ignore_invalid_castling_rights)
        .or_else(PositionError::ignore_too_much_material)
        .ok()?;
        for uci in &self.moves {
            let m = uci.to_move(&pos).ok()?;
            pos.play_unchecked(m);
        }
        Some(pos)
    }
}

/// Engines do not know about all the ways a game can end, for example
/// insufficient material, and may continue the principal variation beyond
/// that point.
pub fn truncate_pv_at_game_end(mut pos: VariantPosition, pv: &mut Vec<UciMove>) {
    for (i, uci) in pv.iter().enumerate() {
        if pos.outcome().known().is_some() {
            pv.truncate(i);
            return;
        }
        match uci.to_move(&pos) {
            Ok(m) => pos.play_unchecked(m),
            Err(_) => return,
        }
    }
}

#[derive(Debug, Clone)]
pub struct PositionResponse {
    pub work: Work,
    pub position_index: Option<PositionIndex>,
    pub url: Option<Url>,

    pub scores: Matrix<Score>,
    pub pvs: Matrix<Vec<UciMove>>,
    pub best_move: Option<UciMove>,
    pub depth: u8,
    pub nodes: u64,
    pub time: Duration,
    pub nps: Option<u32>,
}

impl PositionResponse {
    pub fn to_best(&self) -> AnalysisPart {
        AnalysisPart::Best {
            pv: self.pvs.best().cloned().unwrap_or_default(),
            score: self.scores.best().copied().expect("got score"),
            depth: self.depth,
            nodes: self.nodes,
            time: self.time.as_millis() as u64,
            nps: self.nps,
        }
    }

    pub fn into_matrix(self) -> AnalysisPart {
        AnalysisPart::Matrix {
            pv: self.pvs.matrix,
            score: self.scores.matrix,
            depth: self.depth,
            nodes: self.nodes,
            time: self.time.as_millis() as u64,
            nps: self.nps,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Matrix<T> {
    matrix: Vec<Vec<Option<T>>>,
}

impl<T> Matrix<T> {
    pub fn new() -> Matrix<T> {
        Matrix { matrix: Vec::new() }
    }

    pub fn set(&mut self, multipv: NonZeroU8, depth: u8, v: T) {
        let row = grow_with_and_get_mut(&mut self.matrix, usize::from(multipv.get() - 1), Vec::new);
        *grow_with_and_get_mut(row, usize::from(depth), || None) = Some(v);
    }

    pub fn best(&self) -> Option<&T> {
        self.matrix
            .first()
            .and_then(|row| row.last().and_then(|v| v.as_ref()))
    }
}

#[derive(Debug)]
pub struct ChunkFailed {
    pub batch_id: BatchId,
}

#[derive(Debug)]
pub struct Pull {
    pub responses: Result<Vec<PositionResponse>, ChunkFailed>,
    pub callback: oneshot::Sender<Chunk>,
}

impl Pull {
    pub fn split(
        self,
    ) -> (
        Result<Vec<PositionResponse>, ChunkFailed>,
        oneshot::Sender<Chunk>,
    ) {
        (self.responses, self.callback)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn truncated(variant: Variant, fen: &str, pv: &str) -> String {
        let pos = VariantPosition::from_setup(
            variant,
            fen.parse::<Fen>().expect("fen").into_setup(),
            CastlingMode::Chess960,
        )
        .expect("legal position");
        let mut pv = pv
            .split(' ')
            .map(|m| m.parse().expect("uci"))
            .collect::<Vec<UciMove>>();
        truncate_pv_at_game_end(pos, &mut pv);
        pv.iter()
            .map(|m| m.to_string())
            .collect::<Vec<_>>()
            .join(" ")
    }

    #[test]
    fn test_truncate_pv_at_game_end() {
        // King vs king, from https://github.com/lichess-org/fishnet/issues/309.
        assert_eq!(
            truncated(
                Variant::Chess,
                "8/8/6P1/8/5p1K/R4kr1/8/8 b - - 9 48",
                "f3f2 a3g3 f4g3 g6g7 g3g2 g7g8q g2g1q g8g1 f2g1 h4g3 g1f1 g3f3"
            ),
            "f3f2 a3g3 f4g3 g6g7 g3g2 g7g8q g2g1q g8g1 f2g1"
        );

        // Not over.
        assert_eq!(
            truncated(
                Variant::Chess,
                "8/8/8/8/7K/8/5pk1/8 b - - 0 1",
                "f2f1q h4g4 f1f6"
            ),
            "f2f1q h4g4 f1f6"
        );

        // Checkmate.
        assert_eq!(
            truncated(Variant::Chess, "6k1/5ppp/8/8/8/8/8/R3K3 w - - 0 1", "a1a8"),
            "a1a8"
        );

        // Variant ending.
        assert_eq!(
            truncated(
                Variant::KingOfTheHill,
                "8/8/8/8/8/3K4/8/k7 w - - 0 1",
                "d3d4 a1b1 d4d5"
            ),
            "d3d4"
        );

        // Illegal moves are left alone.
        assert_eq!(
            truncated(Variant::Chess, "8/8/8/8/7K/8/5pk1/8 b - - 0 1", "a1a2 h4g4"),
            "a1a2 h4g4"
        );
    }
}
