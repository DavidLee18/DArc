//! Post-quantum archive signing & verification (NIST FIPS 204 ML-DSA-87 + FIPS 202 SHA3-512).
//!
//! ## Wire format (trailing envelope, zero impact on unsigned archives)
//! ```text
//! [ ... complete DArc archive (or SFX + archive) of N bytes ... ]
//! [ magic:        b"DARCSIG1" (8 bytes) ]
//! [ alg_id:       u8 = 1 (ML-DSA-87 over SHA3-512) ]
//! [ sig_len:      u32_le (= 4627) ]
//! [ sig_bytes:    ML-DSA-87 signature (sig_len bytes) ]
//! [ signed_len:   u64_le (= N) ]
//! [ trailer_magic:b"DARCSIG1" (8 bytes) ]
//! ```
//!
//! - Unsigned archives are byte-for-byte untouched.
//! - Signed archives cover **every byte** `0..N` of the archive (including SFX
//!   stub, `--autorun`, encryption headers, recovery blocks, and footer).
//! - Signing and verification stream the payload through `Sha3_512Hasher` in
//!   64 KiB chunks (O(1) RAM regardless of archive size).
//! - `archive::read_footer*` checks [`payload_end_before_signature`] so signed
//!   archives still open normally even though the 4,656-byte trailer exceeds
//!   `block::SCAN_MAX` (4,096).

use darc_crypto::kdf::Sha3_512Hasher;
use darc_crypto::sig::{
    mldsa87_sign, mldsa87_verify, ARCHIVE_SIG_CONTEXT, MLDSA87_SIG_LEN,
};
use std::fs::{File, OpenOptions};
use std::io::{Read, Seek, SeekFrom, Write};
use std::path::Path;

const MAGIC: &[u8; 8] = b"DARCSIG1";
const ALG_MLDSA87_SHA3_512: u8 = 1;
const HEADER_LEN: u64 = 8 + 1 + 4;
const FOOTER_LEN: u64 = 8 + 8;

/// Errors while signing or verifying an archive.
#[derive(Debug)]
pub enum Error {
    Io(std::io::Error),
    NotSigned,
    Malformed,
    UnsupportedAlgorithm(u8),
    Crypto(darc_crypto::sig::SigError),
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::Io(e) => write!(f, "{e}"),
            Error::NotSigned => write!(f, "archive is not signed"),
            Error::Malformed => write!(f, "malformed archive signature trailer"),
            Error::UnsupportedAlgorithm(a) => write!(f, "unsupported signature algorithm id {a}"),
            Error::Crypto(e) => write!(f, "{e}"),
        }
    }
}

impl std::error::Error for Error {}

impl From<std::io::Error> for Error {
    fn from(e: std::io::Error) -> Self {
        Error::Io(e)
    }
}

impl From<darc_crypto::sig::SigError> for Error {
    fn from(e: darc_crypto::sig::SigError) -> Self {
        Error::Crypto(e)
    }
}

/// Inspect a byte slice to see if it ends with a valid `DARCSIG1` trailer;
/// if so, returns the byte offset `signed_len` where the underlying archive ends.
pub fn payload_end_in_slice(data: &[u8]) -> Option<usize> {
    let total = data.len() as u64;
    if total < HEADER_LEN + FOOTER_LEN {
        return None;
    }
    let tail_magic_at = (total - 8) as usize;
    if &data[tail_magic_at..] != MAGIC {
        return None;
    }
    let signed_len_at = (total - FOOTER_LEN) as usize;
    let mut len_bytes = [0u8; 8];
    len_bytes.copy_from_slice(&data[signed_len_at..tail_magic_at]);
    let signed_len = u64::from_le_bytes(len_bytes);
    if signed_len + HEADER_LEN + FOOTER_LEN > total {
        return None;
    }
    let hdr_at = signed_len as usize;
    if &data[hdr_at..hdr_at + 8] != MAGIC {
        return None;
    }
    let mut slen_bytes = [0u8; 4];
    slen_bytes.copy_from_slice(&data[hdr_at + 9..hdr_at + 13]);
    let sig_len = u64::from(u32::from_le_bytes(slen_bytes));
    if signed_len.checked_add(HEADER_LEN)?.checked_add(sig_len)?.checked_add(FOOTER_LEN)? != total {
        return None;
    }
    Some(hdr_at)
}

/// Inspect an open file to see if it ends with a `DARCSIG1` trailer; if so,
/// returns `Some(signed_len)` (the end of the archive proper, before the signature).
pub fn payload_end_in_file(f: &mut File, file_len: u64) -> std::io::Result<Option<u64>> {
    if file_len < HEADER_LEN + FOOTER_LEN {
        return Ok(None);
    }
    let mut footer = [0u8; FOOTER_LEN as usize];
    f.seek(SeekFrom::Start(file_len - FOOTER_LEN))?;
    f.read_exact(&mut footer)?;
    if &footer[8..16] != MAGIC {
        return Ok(None);
    }
    let mut len_bytes = [0u8; 8];
    len_bytes.copy_from_slice(&footer[0..8]);
    let signed_len = u64::from_le_bytes(len_bytes);
    if signed_len.saturating_add(HEADER_LEN + FOOTER_LEN) > file_len {
        return Ok(None);
    }
    let mut header = [0u8; HEADER_LEN as usize];
    f.seek(SeekFrom::Start(signed_len))?;
    f.read_exact(&mut header)?;
    if &header[0..8] != MAGIC {
        return Ok(None);
    }
    let mut slen_bytes = [0u8; 4];
    slen_bytes.copy_from_slice(&header[9..13]);
    let sig_len = u64::from(u32::from_le_bytes(slen_bytes));
    let expected_total = match signed_len
        .checked_add(HEADER_LEN)
        .and_then(|v| v.checked_add(sig_len))
        .and_then(|v| v.checked_add(FOOTER_LEN))
    {
        Some(v) => v,
        None => return Ok(None),
    };
    if expected_total != file_len {
        return Ok(None);
    }
    Ok(Some(signed_len))
}

fn hash_prefix(f: &mut File, len: u64) -> std::io::Result<[u8; 64]> {
    f.seek(SeekFrom::Start(0))?;
    let mut hasher = Sha3_512Hasher::new();
    let mut buf = [0u8; 64 * 1024];
    let mut rem = len;
    while rem > 0 {
        let want = (rem as usize).min(buf.len());
        f.read_exact(&mut buf[..want])?;
        hasher.update(&buf[..want]);
        rem -= want as u64;
    }
    Ok(hasher.finalize())
}

/// Sign an archive file in place using a FIPS 204 ML-DSA-87 secret seed.
///
/// If the file already carries a `DARCSIG1` trailer, it is replaced so
/// re-signing stays idempotent.
pub fn sign_archive_file(path: &Path, secret_seed: &[u8]) -> Result<(), Error> {
    let mut f = OpenOptions::new().read(true).write(true).open(path)?;
    let file_len = f.metadata()?.len();
    let signed_len = match payload_end_in_file(&mut f, file_len)? {
        Some(existing) => {
            f.set_len(existing)?;
            existing
        }
        None => file_len,
    };
    let digest = hash_prefix(&mut f, signed_len)?;
    let sig = mldsa87_sign(secret_seed, &digest, ARCHIVE_SIG_CONTEXT)?;
    if sig.len() != MLDSA87_SIG_LEN {
        return Err(Error::Crypto(darc_crypto::sig::SigError::InvalidSignature));
    }

    f.seek(SeekFrom::Start(signed_len))?;
    f.write_all(MAGIC)?;
    f.write_all(&[ALG_MLDSA87_SHA3_512])?;
    f.write_all(&(sig.len() as u32).to_le_bytes())?;
    f.write_all(&sig)?;
    f.write_all(&signed_len.to_le_bytes())?;
    f.write_all(MAGIC)?;
    f.flush()?;
    Ok(())
}

/// Verify an archive file's trailing ML-DSA-87 signature against `public_vk`.
pub fn verify_archive_file(path: &Path, public_vk: &[u8]) -> Result<(), Error> {
    let mut f = File::open(path)?;
    let file_len = f.metadata()?.len();
    if file_len < HEADER_LEN + FOOTER_LEN {
        return Err(Error::NotSigned);
    }
    let mut footer = [0u8; FOOTER_LEN as usize];
    f.seek(SeekFrom::Start(file_len - FOOTER_LEN))?;
    f.read_exact(&mut footer)?;
    if &footer[8..16] != MAGIC {
        return Err(Error::NotSigned);
    }
    let mut len_bytes = [0u8; 8];
    len_bytes.copy_from_slice(&footer[0..8]);
    let signed_len = u64::from_le_bytes(len_bytes);
    if signed_len.saturating_add(HEADER_LEN + FOOTER_LEN) > file_len {
        return Err(Error::Malformed);
    }

    let mut header = [0u8; HEADER_LEN as usize];
    f.seek(SeekFrom::Start(signed_len))?;
    f.read_exact(&mut header)?;
    if &header[0..8] != MAGIC {
        return Err(Error::Malformed);
    }
    let alg = header[8];
    if alg != ALG_MLDSA87_SHA3_512 {
        return Err(Error::UnsupportedAlgorithm(alg));
    }
    let mut slen_bytes = [0u8; 4];
    slen_bytes.copy_from_slice(&header[9..13]);
    let sig_len = u32::from_le_bytes(slen_bytes) as usize;
    let expected_total = signed_len
        .checked_add(HEADER_LEN)
        .and_then(|v| v.checked_add(sig_len as u64))
        .and_then(|v| v.checked_add(FOOTER_LEN))
        .ok_or(Error::Malformed)?;
    if expected_total != file_len || sig_len != MLDSA87_SIG_LEN {
        return Err(Error::Malformed);
    }

    let mut sig = vec![0u8; sig_len];
    f.read_exact(&mut sig)?;

    let digest = hash_prefix(&mut f, signed_len)?;
    mldsa87_verify(public_vk, &digest, ARCHIVE_SIG_CONTEXT, &sig)?;
    Ok(())
}

/// Read and decode an armored FIPS 204 ML-DSA-87 public verification key file.
pub fn load_public_key(path: &Path) -> Result<Vec<u8>, Error> {
    let text = std::fs::read_to_string(path)?;
    Ok(darc_crypto::sig::decode_public_key_armor(&text)?)
}

/// Read and decode an armored FIPS 204 ML-DSA-87 secret signing seed file.
pub fn load_secret_key(
    path: &Path,
) -> Result<zeroize::Zeroizing<[u8; darc_crypto::sig::SEED_LEN]>, Error> {
    let text = std::fs::read_to_string(path)?;
    Ok(darc_crypto::sig::decode_secret_key_armor(&text)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sign_verify_and_detect_tampering_on_file() {
        let dir = std::env::temp_dir().join(format!("darc-sig-test-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("mkdir");
        let path = dir.join("sample.arc");
        let original = b"synthetic archive bytes 0123456789".repeat(2000);
        std::fs::write(&path, &original).expect("write");

        let (vk, sk) = darc_crypto::sig::mldsa87_keygen().expect("keygen");
        assert!(matches!(verify_archive_file(&path, &vk), Err(Error::NotSigned)));

        sign_archive_file(&path, &*sk).expect("sign");
        verify_archive_file(&path, &vk).expect("verify");

        // Re-signing replaces the existing trailer cleanly.
        sign_archive_file(&path, &*sk).expect("re-sign");
        verify_archive_file(&path, &vk).expect("verify after re-sign");

        // payload_end_in_slice recovers exact original length.
        let signed_bytes = std::fs::read(&path).expect("read");
        assert_eq!(payload_end_in_slice(&signed_bytes), Some(original.len()));

        // Flip 1 bit in archive payload -> verification MUST fail.
        let mut tampered = signed_bytes.clone();
        tampered[42] ^= 0x01;
        std::fs::write(&path, &tampered).expect("write tampered");
        assert!(verify_archive_file(&path, &vk).is_err());

        // Append trailing garbage after trailer -> verification MUST fail.
        let mut appended = signed_bytes;
        appended.push(0x00);
        std::fs::write(&path, &appended).expect("write appended");
        assert!(verify_archive_file(&path, &vk).is_err());

        let _ = std::fs::remove_dir_all(&dir);
    }
}
