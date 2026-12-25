use std::{env, fmt, io, io::Write as _, time::Duration};

use futures_util::StreamExt as _;
use minisign_verify::{PublicKey, Signature, StreamVerifier};
use reqwest::Client;
use self_replace::self_replace;
use semver::Version;
use serde::Deserialize;
use tempfile::NamedTempFile;
use tokio::time::{error::Elapsed, timeout};

use crate::logger::Logger;

const BUCKET_URL: &str = "https://fishnet-releases.s3.dualstack.eu-west-3.amazonaws.com";

/// Releases must be signed with one of these minisign keys. The secret key for
/// `backup.pub` is kept offline, to be able to replace `release.pub`.
const PUBLIC_KEYS: [&str; 2] = [
    include_str!("../keys/release.pub"),
    include_str!("../keys/backup.pub"),
];

pub async fn auto_update(
    verbose: bool,
    client: &Client,
    logger: &Logger,
) -> Result<UpdateSuccess, UpdateError> {
    if verbose {
        logger.headline("Updating ...");
    }

    // Find relevant updates.
    logger.fishnet_info("Checking for updates (--auto-update) ...");
    let current = Version::parse(env!("CARGO_PKG_VERSION")).expect("valid package version");
    let latest = latest_release(client).await?;
    logger.debug(&format!(
        "Current release is v{}, latest is v{}",
        current, latest.version
    ));
    if latest.version <= current {
        return Ok(UpdateSuccess::UpToDate(current));
    }

    // Fetch signature.
    logger.fishnet_info(&format!("Downloading v{} ...", latest.version));
    let signature = Signature::decode(
        &client
            .get(format!("{BUCKET_URL}/{}", latest.signature_key()))
            .send()
            .await?
            .error_for_status()?
            .text()
            .await?,
    )?;
    let public_keys = public_keys();
    let mut verifier = latest.verifier(&public_keys, &signature)?;

    // Request download.
    let mut temp_exe = NamedTempFile::with_prefix("fishnet-auto-update")?;
    let mut download = timeout(
        Duration::from_secs(30),
        client
            .get(format!("{BUCKET_URL}/{}", latest.key()))
            .timeout(Duration::from_secs(15 * 60)) // Override default meant for small requests
            .send(),
    )
    .await??
    .error_for_status()?
    .bytes_stream();

    // Download.
    while let Some(part) = timeout(Duration::from_secs(30), download.next()).await? {
        let part = part?;
        verifier.update(&part);
        temp_exe.write_all(&part)?;
    }
    temp_exe.flush()?;

    // Verify signature.
    verifier.finalize()?;

    // Replace current executable.
    self_replace(temp_exe)?;
    Ok(UpdateSuccess::Updated(latest.version))
}

async fn latest_release(client: &Client) -> Result<Release, UpdateError> {
    let bucket: ListBucket = quick_xml::de::from_str(
        &client
            .get(format!("{BUCKET_URL}/?list-type=2"))
            .send()
            .await?
            .error_for_status()?
            .text()
            .await?,
    )?;

    let filename = effective_filename();
    bucket
        .contents
        .into_iter()
        .flat_map(Content::release)
        .filter(|release| release.filename == filename)
        .max_by_key(|release| release.version.clone())
        .ok_or(UpdateError::NoReleases)
}

fn effective_target() -> &'static str {
    match env!("FISHNET_TARGET") {
        "x86_64-unknown-linux-gnu" => "x86_64-unknown-linux-musl",
        "aarch64-unknown-linux-gnu" => "aarch64-unknown-linux-musl",
        other => other,
    }
}

fn effective_filename() -> String {
    format!("fishnet-{}{}", effective_target(), env::consts::EXE_SUFFIX)
}

fn public_keys() -> Vec<PublicKey> {
    PUBLIC_KEYS
        .into_iter()
        .flat_map(PublicKey::decode)
        .collect()
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "PascalCase")]
struct ListBucket {
    contents: Vec<Content>,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "PascalCase")]
struct Content {
    key: String,
}

impl Content {
    fn release(self) -> Option<Release> {
        let (tag, filename) = self.key.split_once('/')?;
        Some(Release {
            version: tag.strip_prefix('v')?.parse().ok()?,
            filename: filename.to_owned(),
        })
    }
}

#[derive(Debug, Clone)]
struct Release {
    version: Version,
    filename: String,
}

impl Release {
    fn key(&self) -> String {
        format!("v{}/{}", self.version, self.filename)
    }

    fn signature_key(&self) -> String {
        format!("signatures/{}.minisig2", self.key())
    }

    /// Starts verifying a download of this release.
    ///
    /// The trusted comment must match, so that a validly signed binary cannot
    /// be passed off as a different version or target. It is authenticated
    /// together with the contents when finalizing the verifier.
    fn verifier<'a>(
        &self,
        public_keys: &'a [PublicKey],
        signature: &'a Signature,
    ) -> Result<StreamVerifier<'a>, UpdateError> {
        if signature.trusted_comment() != format!("fishnet v{} {}", self.version, self.filename) {
            return Err(UpdateError::SignatureMismatch);
        }
        public_keys
            .iter()
            .find_map(|public_key| public_key.verify_stream(signature).ok())
            .ok_or(UpdateError::UntrustedKey)
    }
}

pub enum UpdateSuccess {
    Updated(Version),
    UpToDate(Version),
}

#[derive(Debug)]
pub enum UpdateError {
    NoReleases,
    Network(reqwest::Error),
    Timeout,
    Xml(quick_xml::DeError),
    Io(io::Error),
    Signature(minisign_verify::Error),
    SignatureMismatch,
    UntrustedKey,
}

impl fmt::Display for UpdateError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            UpdateError::NoReleases => {
                write!(f, "auto update not supported for {}", effective_target())
            }
            UpdateError::Network(err) => write!(f, "{err}"),
            UpdateError::Timeout => f.write_str("download timed out"),
            UpdateError::Xml(err) => write!(f, "unexpected response from aws: {err}"),
            UpdateError::Io(err) => write!(f, "{err}"),
            UpdateError::Signature(err) => write!(f, "invalid release signature: {err}"),
            UpdateError::SignatureMismatch => {
                f.write_str("release signature is for a different version or target")
            }
            UpdateError::UntrustedKey => f.write_str("release not signed with a trusted key"),
        }
    }
}

impl From<reqwest::Error> for UpdateError {
    fn from(err: reqwest::Error) -> UpdateError {
        UpdateError::Network(err)
    }
}

impl From<quick_xml::DeError> for UpdateError {
    fn from(err: quick_xml::DeError) -> UpdateError {
        UpdateError::Xml(err)
    }
}

impl From<io::Error> for UpdateError {
    fn from(err: io::Error) -> UpdateError {
        UpdateError::Io(err)
    }
}

impl From<minisign_verify::Error> for UpdateError {
    fn from(err: minisign_verify::Error) -> UpdateError {
        UpdateError::Signature(err)
    }
}

impl From<Elapsed> for UpdateError {
    fn from(_err: Elapsed) -> UpdateError {
        UpdateError::Timeout
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_list_bucket() {
        let sample = r#"
            <?xml version="1.0" encoding="UTF-8"?>
            <ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/">
              <Name>fishnet-releases</Name>
              <Prefix/>
              <KeyCount>74</KeyCount>
              <MaxKeys>1000</MaxKeys>
              <IsTruncated>false</IsTruncated>
              <Contents>
                <Key>v2.6.10/fishnet-v2.6.10-aarch64-apple-darwin</Key>
                <LastModified>2023-05-01T16:27:52.000Z</LastModified>
                <ETag>"f7ed5e695e421adbf153ee35a4d46fca-6"</ETag>
                <Size>30471464</Size>
                <StorageClass>STANDARD</StorageClass>
              </Contents>
            </ListBucketResult>"#;

        let bucket: ListBucket = quick_xml::de::from_str(sample).unwrap();
        let release = bucket.contents[0].clone().release().unwrap();
        assert_eq!(release.version, Version::new(2, 6, 10));
        assert_eq!(release.filename, "fishnet-v2.6.10-aarch64-apple-darwin");
        assert_eq!(
            release.key(),
            "v2.6.10/fishnet-v2.6.10-aarch64-apple-darwin"
        );
        assert_eq!(
            release.signature_key(),
            "signatures/v2.6.10/fishnet-v2.6.10-aarch64-apple-darwin.minisig2"
        );
    }

    #[test]
    fn test_signature_is_not_a_release() {
        let content = Content {
            key: "signatures/v2.16.0/fishnet-x86_64-unknown-linux-musl.minisig2".to_owned(),
        };
        assert!(content.release().is_none());
    }

    const TEST_KEY: &str = "RWTZKivg2oqFYMvuSTVbjJr5CKC8OiapvCNMGhbHt0b8VdAzhg30Gd2k";
    const OTHER_TEST_KEY: &str = "RWS20MKgQv4yV6+H2plWuCoEz+lzwUDXIokoXCzY/Uh2JvJhnZPXDHf4";
    const TEST_SIGNATURE: &str = "untrusted comment: signature from minisign secret key
RUTZKivg2oqFYNBfYY2jYzPdij5qpM0bs2IjjJnNyOS4QDATBVRKuWSIEAmN5xtbGcHvFBKN93gWkJ+fbtjIW5w7d6oJhs+N/Qs=
trusted comment: fishnet v2.16.0 fishnet-x86_64-unknown-linux-musl
AIH4dZ380miM8phoLSNthS0BcM5qg0ozih7CINg0fk8zDhSr6IsiNgR+CruObU4rIWM/IIYW4Po8RQCvvraaCw==";

    fn verify(
        keys: &[&str],
        signature: &str,
        key: &str,
        contents: &[u8],
    ) -> Result<(), UpdateError> {
        let public_keys: Vec<_> = keys
            .iter()
            .map(|key| PublicKey::from_base64(key).unwrap())
            .collect();
        let signature = Signature::decode(signature).unwrap();
        let release = Content {
            key: key.to_owned(),
        }
        .release()
        .unwrap();
        let mut verifier = release.verifier(&public_keys, &signature)?;
        for part in contents.chunks(3) {
            verifier.update(part);
        }
        Ok(verifier.finalize()?)
    }

    #[test]
    fn test_verify_release() {
        let key = "v2.16.0/fishnet-x86_64-unknown-linux-musl";

        // Any trusted key is sufficient.
        verify(&[TEST_KEY, OTHER_TEST_KEY], TEST_SIGNATURE, key, b"test").unwrap();
        verify(&[OTHER_TEST_KEY, TEST_KEY], TEST_SIGNATURE, key, b"test").unwrap();

        // Untrusted key.
        for keys in [&[][..], &[OTHER_TEST_KEY][..]] {
            assert!(matches!(
                verify(keys, TEST_SIGNATURE, key, b"test"),
                Err(UpdateError::UntrustedKey)
            ));
        }

        // Modified contents.
        assert!(matches!(
            verify(&[TEST_KEY], TEST_SIGNATURE, key, b"tesT"),
            Err(UpdateError::Signature(_))
        ));

        // Validly signed, but presented as a different version or target.
        for key in [
            "v99.0.0/fishnet-x86_64-unknown-linux-musl",
            "v2.16.0/fishnet-aarch64-unknown-linux-musl",
        ] {
            assert!(matches!(
                verify(&[TEST_KEY], TEST_SIGNATURE, key, b"test"),
                Err(UpdateError::SignatureMismatch)
            ));
        }

        // Forged trusted comment.
        assert!(matches!(
            verify(
                &[TEST_KEY],
                &TEST_SIGNATURE.replace("v2.16.0", "v99.0.0"),
                "v99.0.0/fishnet-x86_64-unknown-linux-musl",
                b"test"
            ),
            Err(UpdateError::Signature(_))
        ));
    }
}
