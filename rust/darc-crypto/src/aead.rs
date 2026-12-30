//! Chunked streaming AES-256-GCM authenticated encryption (AEAD).
//!
//! ## Post-quantum security
//! AES-256 provides 128-bit post-quantum confidentiality against Grover's
//! algorithm (NIST PQC Level 5 / CNSA 2.0). Pairing it with GCM authentication
//! tags eliminates the ciphertext malleability of DArc's legacy unauthenticated
//! CTR/CFB modes (where an attacker could flip ciphertext bits and adjust
//! linear CRC-32).
//!
//! ## Streaming wire format
//! Plaintext is partitioned into chunks of at most [`CHUNK_SIZE`] (64 KiB) so
//! encryption and decryption run in bounded memory through DArc's streaming
//! pipeline (`pipe.rs`):
//!
//! ```text
//! repeat for chunk_index = 0, 1, ...:
//!   [flags_and_len: u32_le]    bit 31 = is_final (1 on last chunk, 0 otherwise)
//!                              bits 0..=30 = plaintext chunk length (<= 65536)
//!   [ciphertext: len bytes]    AES-256-GCM ciphertext
//!   [tag: 16 bytes]            128-bit GHASH authentication tag
//! ```
//!
//! Each chunk uses:
//! - **Nonce (12 bytes):** `base_nonce XOR [chunk_index_le (8B), 0, 0, 0, is_final]`
//!   (unique per chunk and distinct between non-final and final chunks, preventing
//!   nonce reuse, reordering, and truncation).
//! - **AAD (20 bytes):** `b"DARC-GCM1" (9B) || chunk_index_le (8B) || flags_and_len_le (4B)`
//!   (binds chunk position, length, and finality into the authentication tag).
//!
//! An empty plaintext emits a single final 0-byte chunk (4 + 16 = 20 bytes) so
//! even empty encrypted blocks are cryptographically authenticated. Any
//! trailing bytes after the final chunk are rejected as tampering.

use aes_gcm::{
    aead::{consts::U12, AeadInOut, KeyInit},
    Aes256Gcm, Nonce, Tag,
};
use std::io::{Read, Write};
use zeroize::Zeroizing;

/// Plaintext bytes per authenticated chunk (64 KiB).
pub const CHUNK_SIZE: usize = 64 * 1024;
/// Required AES-256 key length in bytes.
pub const KEY_LEN: usize = 32;
/// Required AES-256-GCM base nonce length in bytes.
pub const NONCE_LEN: usize = 12;
/// AES-GCM authentication tag length in bytes.
pub const TAG_LEN: usize = 16;

const FINAL_FLAG: u32 = 1 << 31;
const LEN_MASK: u32 = !FINAL_FLAG;
const AAD_DOMAIN: &[u8; 9] = b"DARC-GCM1";

/// Errors from AES-256-GCM encryption or decryption.
#[derive(Debug)]
pub enum AeadError {
    /// Key was not 32 bytes or base nonce was not 12 bytes.
    InvalidKeyOrNonce,
    /// Ciphertext failed authentication, was truncated, or had trailing garbage.
    AuthenticationFailed,
    /// Underlying reader or writer failed.
    Io(std::io::Error),
}

impl std::fmt::Display for AeadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            AeadError::InvalidKeyOrNonce => write!(f, "invalid AES-256-GCM key or nonce length"),
            AeadError::AuthenticationFailed => {
                write!(f, "AES-256-GCM authentication failed (wrong key or tampered ciphertext)")
            }
            AeadError::Io(e) => write!(f, "{e}"),
        }
    }
}

impl std::error::Error for AeadError {}

impl From<std::io::Error> for AeadError {
    fn from(e: std::io::Error) -> Self {
        AeadError::Io(e)
    }
}

fn chunk_nonce(base: &[u8; NONCE_LEN], index: u64, is_final: bool) -> Nonce<U12> {
    let mut n = *base;
    let idx = index.to_le_bytes();
    for i in 0..8 {
        n[i] ^= idx[i];
    }
    if is_final {
        n[11] ^= 0x01;
    }
    Nonce::<U12>::from(n)
}

fn chunk_aad(index: u64, header_word: u32) -> [u8; 21] {
    let mut aad = [0u8; 21];
    aad[..9].copy_from_slice(AAD_DOMAIN);
    aad[9..17].copy_from_slice(&index.to_le_bytes());
    aad[17..21].copy_from_slice(&header_word.to_le_bytes());
    aad
}

fn read_full_chunk<R: Read + ?Sized>(reader: &mut R, buf: &mut [u8]) -> std::io::Result<usize> {
    let mut filled = 0usize;
    while filled < buf.len() {
        match reader.read(&mut buf[filled..]) {
            Ok(0) => break,
            Ok(n) => filled += n,
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        }
    }
    Ok(filled)
}

fn read_exact_or_eof<R: Read + ?Sized>(reader: &mut R, buf: &mut [u8]) -> std::io::Result<bool> {
    let mut filled = 0usize;
    while filled < buf.len() {
        match reader.read(&mut buf[filled..]) {
            Ok(0) if filled == 0 => return Ok(false),
            Ok(0) => {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::UnexpectedEof,
                    "truncated AEAD chunk",
                ));
            }
            Ok(n) => filled += n,
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        }
    }
    Ok(true)
}

/// Encrypt a stream with chunked AES-256-GCM.
pub fn encrypt_stream<R: Read + ?Sized, W: Write + ?Sized>(
    key: &[u8],
    base_nonce: &[u8],
    reader: &mut R,
    writer: &mut W,
) -> Result<(), AeadError> {
    if key.len() != KEY_LEN || base_nonce.len() != NONCE_LEN {
        return Err(AeadError::InvalidKeyOrNonce);
    }
    let mut base = [0u8; NONCE_LEN];
    base.copy_from_slice(base_nonce);
    let cipher = Aes256Gcm::new_from_slice(key).map_err(|_| AeadError::InvalidKeyOrNonce)?;

    let mut cur = Zeroizing::new(vec![0u8; CHUNK_SIZE]);
    let mut next = Zeroizing::new(vec![0u8; CHUNK_SIZE]);
    let mut cur_len = read_full_chunk(reader, &mut cur)?;
    let mut index: u64 = 0;

    loop {
        let next_len = match cur_len {
            0 => 0,
            _ => read_full_chunk(reader, &mut next)?,
        };
        let is_final = next_len == 0;
        let header_word = (cur_len as u32) | if is_final { FINAL_FLAG } else { 0 };
        let nonce = chunk_nonce(&base, index, is_final);
        let aad = chunk_aad(index, header_word);
        let tag = cipher
            .encrypt_inout_detached(&nonce, &aad, (&mut cur[..cur_len]).into())
            .map_err(|_| AeadError::AuthenticationFailed)?;

        writer.write_all(&header_word.to_le_bytes())?;
        writer.write_all(&cur[..cur_len])?;
        writer.write_all(&tag)?;

        if is_final {
            break;
        }
        std::mem::swap(&mut cur, &mut next);
        cur_len = next_len;
        index = index.checked_add(1).ok_or(AeadError::AuthenticationFailed)?;
    }
    Ok(())
}

/// Decrypt and authenticate a chunked AES-256-GCM stream.
///
/// Every chunk's authentication tag is verified before its plaintext bytes are
/// written to `writer`. Truncation, chunk reordering, bit flips, or trailing
/// bytes after the final chunk all return [`AeadError::AuthenticationFailed`].
pub fn decrypt_stream<R: Read + ?Sized, W: Write + ?Sized>(
    key: &[u8],
    base_nonce: &[u8],
    reader: &mut R,
    writer: &mut W,
) -> Result<(), AeadError> {
    if key.len() != KEY_LEN || base_nonce.len() != NONCE_LEN {
        return Err(AeadError::InvalidKeyOrNonce);
    }
    let mut base = [0u8; NONCE_LEN];
    base.copy_from_slice(base_nonce);
    let cipher = Aes256Gcm::new_from_slice(key).map_err(|_| AeadError::InvalidKeyOrNonce)?;

    let mut buf = Zeroizing::new(vec![0u8; CHUNK_SIZE]);
    let mut index: u64 = 0;
    let mut saw_final = false;

    loop {
        let mut hdr = [0u8; 4];
        match read_exact_or_eof(reader, &mut hdr) {
            Ok(false) => break,
            Ok(true) => {}
            Err(_) => return Err(AeadError::AuthenticationFailed),
        }
        if saw_final {
            // Trailing data after the authenticated final chunk.
            return Err(AeadError::AuthenticationFailed);
        }
        let header_word = u32::from_le_bytes(hdr);
        let is_final = (header_word & FINAL_FLAG) != 0;
        let len = (header_word & LEN_MASK) as usize;
        if len > CHUNK_SIZE {
            return Err(AeadError::AuthenticationFailed);
        }

        if len > 0 && !matches!(read_exact_or_eof(reader, &mut buf[..len]), Ok(true)) {
            return Err(AeadError::AuthenticationFailed);
        }
        let mut tag_bytes = [0u8; TAG_LEN];
        if !matches!(read_exact_or_eof(reader, &mut tag_bytes), Ok(true)) {
            return Err(AeadError::AuthenticationFailed);
        }
        let tag = Tag::from(tag_bytes);
        let nonce = chunk_nonce(&base, index, is_final);
        let aad = chunk_aad(index, header_word);
        cipher
            .decrypt_inout_detached(&nonce, &aad, (&mut buf[..len]).into(), &tag)
            .map_err(|_| AeadError::AuthenticationFailed)?;

        if len > 0 {
            writer.write_all(&buf[..len])?;
        }
        if is_final {
            saw_final = true;
        } else {
            index = index.checked_add(1).ok_or(AeadError::AuthenticationFailed)?;
        }
    }

    if !saw_final {
        return Err(AeadError::AuthenticationFailed);
    }
    Ok(())
}

/// Convenience in-memory encrypt wrapper.
pub fn encrypt_vec(key: &[u8], base_nonce: &[u8], plaintext: &[u8]) -> Result<Vec<u8>, AeadError> {
    let mut r = std::io::Cursor::new(plaintext);
    let mut out = Vec::with_capacity(plaintext.len() + 64);
    encrypt_stream(key, base_nonce, &mut r, &mut out)?;
    Ok(out)
}

/// Convenience in-memory decrypt wrapper.
pub fn decrypt_vec(key: &[u8], base_nonce: &[u8], ciphertext: &[u8]) -> Result<Vec<u8>, AeadError> {
    let mut r = std::io::Cursor::new(ciphertext);
    let mut out = Vec::with_capacity(ciphertext.len());
    decrypt_stream(key, base_nonce, &mut r, &mut out)?;
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn test_key() -> [u8; KEY_LEN] {
        let mut k = [0u8; KEY_LEN];
        for (i, b) in k.iter_mut().enumerate() {
            *b = (i as u8).wrapping_mul(29).wrapping_add(3);
        }
        k
    }

    fn test_nonce() -> [u8; NONCE_LEN] {
        let mut n = [0u8; NONCE_LEN];
        for (i, b) in n.iter_mut().enumerate() {
            *b = (i as u8).wrapping_mul(13).wrapping_add(0x41);
        }
        n
    }

    #[test]
    fn round_trips_empty_single_and_multi_chunk_payloads() {
        let key = test_key();
        let nonce = test_nonce();
        for len in [0usize, 1, 17, CHUNK_SIZE - 1, CHUNK_SIZE, CHUNK_SIZE + 1, CHUNK_SIZE * 3 + 77]
        {
            let plain: Vec<u8> = (0..len).map(|i| (i.wrapping_mul(37) ^ (i >> 5)) as u8).collect();
            let ct = encrypt_vec(&key, &nonce, &plain).expect("encrypt");
            let pt = decrypt_vec(&key, &nonce, &ct).expect("decrypt");
            assert_eq!(pt, plain, "len={len}");
        }
    }

    #[test]
    fn rejects_bit_flip_truncation_and_trailing_bytes() {
        let key = test_key();
        let nonce = test_nonce();
        let plain = vec![b'A'; CHUNK_SIZE + 500];
        let ct = encrypt_vec(&key, &nonce, &plain).expect("encrypt");

        // Bit flip in header, body, or tag.
        for pos in [0, 4, 100, CHUNK_SIZE + 10, ct.len() - 1] {
            let mut bad = ct.clone();
            bad[pos] ^= 0x01;
            assert!(
                matches!(decrypt_vec(&key, &nonce, &bad), Err(AeadError::AuthenticationFailed)),
                "flip at {pos} should fail auth"
            );
        }

        // Truncate after first chunk (drops final chunk).
        let first_chunk_only = &ct[..4 + CHUNK_SIZE + TAG_LEN];
        assert!(matches!(
            decrypt_vec(&key, &nonce, first_chunk_only),
            Err(AeadError::AuthenticationFailed)
        ));

        // Append trailing byte after final chunk.
        let mut extra = ct.clone();
        extra.push(0);
        assert!(matches!(
            decrypt_vec(&key, &nonce, &extra),
            Err(AeadError::AuthenticationFailed)
        ));
    }
}
