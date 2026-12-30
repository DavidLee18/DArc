//! Post-quantum hashing, MAC, and memory-hard key derivation primitives.
//!
//! - **SHA3-512** (FIPS 202): 512-bit digest -> 256-bit post-quantum preimage
//!   resistance and >= 170-bit quantum collision resistance (CNSA 2.0 / NIST
//!   Category 5 aligned).
//! - **HMAC-SHA3-512** & domain-separated key expansion: used to combine
//!   ML-KEM-1024 shared secrets (and optional passwords) with per-block salts.
//! - **Argon2id** (RFC 9106): memory-hard password-based KDF replacing legacy
//!   PBKDF2 for new archives, while PBKDF2-HMAC-SHA-512 remains available for
//!   decrypting legacy archives.
//! - **Constant-time equality** (`ct_eq`) via `subtle::ConstantTimeEq`.

use argon2::{Algorithm, Argon2, Params, Version};
use sha3::{Digest, Sha3_512};
use subtle::ConstantTimeEq;
use zeroize::Zeroizing;

/// Default Argon2id memory cost in KiB (64 MiB — OWASP recommended baseline).
pub const ARGON2_DEFAULT_MEM_KIB: u32 = 65_536;
/// Default Argon2id time cost (iterations).
pub const ARGON2_DEFAULT_TIME: u32 = 3;
/// Default Argon2id parallelism (lanes).
pub const ARGON2_DEFAULT_LANES: u32 = 1;

/// SHA3-512 sponge rate (block size for RFC 2104 HMAC) in bytes: (1600 - 2*512) / 8 = 72.
const SHA3_512_BLOCK_SIZE: usize = 72;

/// Errors from post-quantum KDF routines.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KdfError {
    /// Output length or Argon2id parameters were invalid.
    InvalidParams,
    /// Key derivation failed internally.
    Failed,
}

impl std::fmt::Display for KdfError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            KdfError::InvalidParams => write!(f, "invalid key derivation parameters"),
            KdfError::Failed => write!(f, "key derivation failed"),
        }
    }
}

impl std::error::Error for KdfError {}

/// Compute a 512-bit FIPS 202 SHA3-512 digest.
pub fn sha3_512(data: &[u8]) -> [u8; 64] {
    let mut h = Sha3_512::new();
    h.update(data);
    let out = h.finalize();
    let mut arr = [0u8; 64];
    arr.copy_from_slice(&out);
    arr
}

/// Streaming SHA3-512 hasher for multi-gigabyte archive signing/verification.
pub struct Sha3_512Hasher {
    inner: Sha3_512,
}

impl Sha3_512Hasher {
    pub fn new() -> Self {
        Self { inner: Sha3_512::new() }
    }

    pub fn update(&mut self, data: &[u8]) {
        self.inner.update(data);
    }

    pub fn finalize(self) -> [u8; 64] {
        let out = self.inner.finalize();
        let mut arr = [0u8; 64];
        arr.copy_from_slice(&out);
        arr
    }
}

impl Default for Sha3_512Hasher {
    fn default() -> Self {
        Self::new()
    }
}

/// Compute a 512-bit RFC 2104 HMAC-SHA3-512 tag (block size = 72 bytes).
pub fn hmac_sha3_512(key: &[u8], data: &[u8]) -> [u8; 64] {
    let mut k_block = Zeroizing::new([0u8; SHA3_512_BLOCK_SIZE]);
    if key.len() > SHA3_512_BLOCK_SIZE {
        let hashed = sha3_512(key);
        k_block[..64].copy_from_slice(&hashed);
    } else {
        k_block[..key.len()].copy_from_slice(key);
    }

    let mut ipad = Zeroizing::new([0x36u8; SHA3_512_BLOCK_SIZE]);
    let mut opad = Zeroizing::new([0x5cu8; SHA3_512_BLOCK_SIZE]);
    for i in 0..SHA3_512_BLOCK_SIZE {
        ipad[i] ^= k_block[i];
        opad[i] ^= k_block[i];
    }

    let mut inner = Sha3_512::new();
    inner.update(&ipad[..]);
    inner.update(data);
    let inner_digest = Zeroizing::new(inner.finalize());

    let mut outer = Sha3_512::new();
    outer.update(&opad[..]);
    outer.update(&inner_digest[..]);
    let out = outer.finalize();
    let mut arr = [0u8; 64];
    arr.copy_from_slice(&out);
    arr
}

/// HKDF-Extract + HKDF-Expand (RFC 5869 construction) over FIPS 202 HMAC-SHA3-512.
///
/// Used to derive 256-bit AEAD keys and check codes from ML-KEM-1024 shared
/// secrets (optionally combined with a password/keyfile) and a per-block salt.
pub fn hkdf_sha3_512(
    ikm: &[u8],
    salt: &[u8],
    info: &[u8],
    out: &mut [u8],
) -> Result<(), KdfError> {
    if out.is_empty() || out.len() > 255 * 64 {
        return Err(KdfError::InvalidParams);
    }
    let prk = Zeroizing::new(hmac_sha3_512(salt, ikm));
    let mut prev: Zeroizing<Vec<u8>> = Zeroizing::new(Vec::new());
    let mut msg: Zeroizing<Vec<u8>> = Zeroizing::new(Vec::with_capacity(64 + info.len() + 1));
    let mut written = 0usize;
    let mut counter = 1u8;
    while written < out.len() {
        msg.clear();
        msg.extend_from_slice(&prev);
        msg.extend_from_slice(info);
        msg.push(counter);
        let block = Zeroizing::new(hmac_sha3_512(&prk[..], &msg));
        let take = (out.len() - written).min(block.len());
        out[written..written + take].copy_from_slice(&block[..take]);
        prev.clear();
        prev.extend_from_slice(&block[..]);
        written += take;
        counter = counter.checked_add(1).ok_or(KdfError::InvalidParams)?;
    }
    Ok(())
}

/// Derive `out.len()` bytes with Argon2id (RFC 9106 v0x13).
pub fn argon2id(
    password: &[u8],
    salt: &[u8],
    mem_kib: u32,
    time_cost: u32,
    lanes: u32,
    out: &mut [u8],
) -> Result<(), KdfError> {
    if out.is_empty() || salt.len() < 8 {
        return Err(KdfError::InvalidParams);
    }
    let params =
        Params::new(mem_kib, time_cost, lanes, Some(out.len())).map_err(|_| KdfError::InvalidParams)?;
    let a2 = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
    a2.hash_password_into(password, salt, out).map_err(|_| KdfError::Failed)
}

/// Constant-time byte-slice equality.
pub fn ct_eq(a: &[u8], b: &[u8]) -> bool {
    a.len() == b.len() && bool::from(a.ct_eq(b))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sha3_512_matches_nist_empty_vector() {
        // NIST FIPS 202 SHA3-512("") test vector.
        let got = sha3_512(b"");
        let hex: String = got.iter().map(|b| format!("{b:02x}")).collect();
        assert_eq!(
            hex,
            "a69f73cca23a9ac5c8b567dc185a756e97c982164fe25859e0d1dcc1475c80a6\
             15b2123af1f5f94c11e3e9402c3ac558f500199d95b6d3e301758586281dcd26"
        );
    }

    #[test]
    fn streaming_sha3_512_matches_one_shot() {
        let data = b"The quick brown fox jumps over the lazy dog";
        let mut h = Sha3_512Hasher::new();
        h.update(&data[..11]);
        h.update(&data[11..]);
        assert_eq!(h.finalize(), sha3_512(data));
    }

    #[test]
    fn argon2id_is_deterministic_and_sensitive_to_inputs() {
        let mut salt = [0u8; 32];
        crate::random::fill_secure(&mut salt).expect("rng");
        let mut k1 = [0u8; 36];
        let mut k2 = [0u8; 36];
        let mut k3 = [0u8; 36];
        argon2id(b"passphrase", &salt, 1024, 1, 1, &mut k1).expect("argon2id");
        argon2id(b"passphrase", &salt, 1024, 1, 1, &mut k2).expect("argon2id");
        argon2id(b"different", &salt, 1024, 1, 1, &mut k3).expect("argon2id");
        assert!(ct_eq(&k1, &k2));
        assert!(!ct_eq(&k1, &k3));
    }

    #[test]
    fn hkdf_sha3_512_domain_separates_info() {
        let mut ikm = [0u8; 32];
        let mut salt = [0u8; 32];
        crate::random::fill_secure(&mut ikm).expect("rng");
        crate::random::fill_secure(&mut salt).expect("rng");
        let mut a = [0u8; 36];
        let mut b = [0u8; 36];
        hkdf_sha3_512(&ikm, &salt, b"ctx-a", &mut a).expect("hkdf a");
        hkdf_sha3_512(&ikm, &salt, b"ctx-b", &mut b).expect("hkdf b");
        assert!(!ct_eq(&a, &b));
    }
}
