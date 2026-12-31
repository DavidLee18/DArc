//! NIST FIPS 203 ML-KEM post-quantum key encapsulation (pure Rust).
//!
//! - **ML-KEM-1024** (NIST Category 5): used for public-key archive encryption
//!   (`darc keygen --type=mlkem`, `darc a --pubkey=...`, `darc x --seckey=...`).
//! - **ML-KEM-768** (NIST Category 3) & **ML-KEM-1024**: also exposed for
//!   `darc-arc`'s TLS 1.3 `X25519MLKEM768` / `MLKEM1024` key-exchange provider.
//!
//! Secret keys are stored in the standard 64-byte FIPS 203 seed format
//! (`d || z`), which deterministically reconstructs the full decapsulation key
//! and keeps key files compact.

use base64::Engine;
use ml_kem::{
    array::Array,
    Decapsulate, DecapsulationKey, EncapsulationKey, KeyExport, MlKem1024, MlKem768, Seed, B32,
};
use zeroize::Zeroizing;

/// ML-KEM-1024 encapsulation (public) key length in bytes (FIPS 203 Table 2).
pub const MLKEM1024_EK_LEN: usize = 1568;
/// ML-KEM-1024 ciphertext length in bytes (FIPS 203 Table 2).
pub const MLKEM1024_CT_LEN: usize = 1568;
/// ML-KEM-768 encapsulation (public) key length in bytes (FIPS 203 Table 2).
pub const MLKEM768_EK_LEN: usize = 1184;
/// ML-KEM-768 ciphertext length in bytes (FIPS 203 Table 2).
pub const MLKEM768_CT_LEN: usize = 1088;
/// Standard FIPS 203 decapsulation seed length (`d || z`).
pub const SEED_LEN: usize = 64;
/// Shared secret length for all ML-KEM parameter sets.
pub const SHARED_SECRET_LEN: usize = 32;

const PUB_BEGIN: &str = "-----BEGIN DARC ML-KEM-1024 PUBLIC KEY-----";
const PUB_END: &str = "-----END DARC ML-KEM-1024 PUBLIC KEY-----";
const SEC_BEGIN: &str = "-----BEGIN DARC ML-KEM-1024 SECRET KEY-----";
const SEC_END: &str = "-----END DARC ML-KEM-1024 SECRET KEY-----";

/// Errors from ML-KEM keygen, encapsulation, decapsulation, or key parsing.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KemError {
    /// OS CSPRNG failed.
    NoEntropy,
    /// Encapsulation key, secret seed, or ciphertext had invalid length or encoding.
    InvalidKey,
    /// Ciphertext had invalid length.
    InvalidCiphertext,
    /// Armored key file header/footer or base64 was malformed.
    InvalidArmor,
}

impl std::fmt::Display for KemError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            KemError::NoEntropy => write!(f, "no secure random source available"),
            KemError::InvalidKey => write!(f, "invalid ML-KEM key"),
            KemError::InvalidCiphertext => write!(f, "invalid ML-KEM ciphertext"),
            KemError::InvalidArmor => write!(f, "invalid armored ML-KEM key file"),
        }
    }
}

impl std::error::Error for KemError {}

/// Generate a fresh ML-KEM-1024 keypair: `(public_ek_1568, secret_seed_64)`.
pub fn mlkem1024_keygen() -> Result<(Vec<u8>, Zeroizing<[u8; SEED_LEN]>), KemError> {
    let mut raw_seed = Zeroizing::new([0u8; SEED_LEN]);
    crate::random::fill_secure(&mut raw_seed[..]).map_err(|_| KemError::NoEntropy)?;
    let seed = Seed::from(*raw_seed);
    let dk = DecapsulationKey::<MlKem1024>::from_seed(seed);
    let ek_bytes = dk.encapsulation_key().to_bytes();
    Ok((ek_bytes.as_slice().to_vec(), raw_seed))
}

/// Encapsulate a fresh 32-byte shared secret to an ML-KEM-1024 public key.
pub fn mlkem1024_encapsulate(
    ek_bytes: &[u8],
) -> Result<(Vec<u8>, Zeroizing<[u8; SHARED_SECRET_LEN]>), KemError> {
    let ek_arr = Array::try_from(ek_bytes).map_err(|_| KemError::InvalidKey)?;
    let ek = EncapsulationKey::<MlKem1024>::new(&ek_arr).map_err(|_| KemError::InvalidKey)?;
    let mut m_raw = Zeroizing::new([0u8; 32]);
    crate::random::fill_secure(&mut m_raw[..]).map_err(|_| KemError::NoEntropy)?;
    let m = B32::from(*m_raw);
    let (ct, ss) = ek.encapsulate_deterministic(&m);
    let mut ss_out = Zeroizing::new([0u8; SHARED_SECRET_LEN]);
    ss_out.copy_from_slice(ss.as_slice());
    Ok((ct.as_slice().to_vec(), ss_out))
}

/// Decapsulate an ML-KEM-1024 ciphertext with a 64-byte FIPS 203 secret seed.
pub fn mlkem1024_decapsulate(
    seed_bytes: &[u8],
    ct_bytes: &[u8],
) -> Result<Zeroizing<[u8; SHARED_SECRET_LEN]>, KemError> {
    let seed_arr: [u8; SEED_LEN] = seed_bytes.try_into().map_err(|_| KemError::InvalidKey)?;
    let ct_arr = Array::try_from(ct_bytes).map_err(|_| KemError::InvalidCiphertext)?;
    let dk = DecapsulationKey::<MlKem1024>::from_seed(Seed::from(seed_arr));
    let ss = dk.decapsulate(&ct_arr);
    let mut ss_out = Zeroizing::new([0u8; SHARED_SECRET_LEN]);
    ss_out.copy_from_slice(ss.as_slice());
    Ok(ss_out)
}

/// Generate a fresh ML-KEM-768 keypair: `(public_ek_1184, secret_seed_64)`.
pub fn mlkem768_keygen() -> Result<(Vec<u8>, Zeroizing<[u8; SEED_LEN]>), KemError> {
    let mut raw_seed = Zeroizing::new([0u8; SEED_LEN]);
    crate::random::fill_secure(&mut raw_seed[..]).map_err(|_| KemError::NoEntropy)?;
    let seed = Seed::from(*raw_seed);
    let dk = DecapsulationKey::<MlKem768>::from_seed(seed);
    let ek_bytes = dk.encapsulation_key().to_bytes();
    Ok((ek_bytes.as_slice().to_vec(), raw_seed))
}

/// Encapsulate a fresh 32-byte shared secret to an ML-KEM-768 public key.
pub fn mlkem768_encapsulate(
    ek_bytes: &[u8],
) -> Result<(Vec<u8>, Zeroizing<[u8; SHARED_SECRET_LEN]>), KemError> {
    let ek_arr = Array::try_from(ek_bytes).map_err(|_| KemError::InvalidKey)?;
    let ek = EncapsulationKey::<MlKem768>::new(&ek_arr).map_err(|_| KemError::InvalidKey)?;
    let mut m_raw = Zeroizing::new([0u8; 32]);
    crate::random::fill_secure(&mut m_raw[..]).map_err(|_| KemError::NoEntropy)?;
    let m = B32::from(*m_raw);
    let (ct, ss) = ek.encapsulate_deterministic(&m);
    let mut ss_out = Zeroizing::new([0u8; SHARED_SECRET_LEN]);
    ss_out.copy_from_slice(ss.as_slice());
    Ok((ct.as_slice().to_vec(), ss_out))
}

/// Decapsulate an ML-KEM-768 ciphertext with a 64-byte FIPS 203 secret seed.
pub fn mlkem768_decapsulate(
    seed_bytes: &[u8],
    ct_bytes: &[u8],
) -> Result<Zeroizing<[u8; SHARED_SECRET_LEN]>, KemError> {
    let seed_arr: [u8; SEED_LEN] = seed_bytes.try_into().map_err(|_| KemError::InvalidKey)?;
    let ct_arr = Array::try_from(ct_bytes).map_err(|_| KemError::InvalidCiphertext)?;
    let dk = DecapsulationKey::<MlKem768>::from_seed(Seed::from(seed_arr));
    let ss = dk.decapsulate(&ct_arr);
    let mut ss_out = Zeroizing::new([0u8; SHARED_SECRET_LEN]);
    ss_out.copy_from_slice(ss.as_slice());
    Ok(ss_out)
}

fn armor_encode(begin: &str, end: &str, bytes: &[u8]) -> String {
    let b64 = base64::engine::general_purpose::STANDARD.encode(bytes);
    let mut out = String::with_capacity(begin.len() + end.len() + b64.len() + 32);
    out.push_str(begin);
    out.push('\n');
    for chunk in b64.as_bytes().chunks(64) {
        if let Ok(line) = std::str::from_utf8(chunk) {
            out.push_str(line);
            out.push('\n');
        }
    }
    out.push_str(end);
    out.push('\n');
    out
}

fn armor_decode(begin: &str, end: &str, text: &str) -> Result<Vec<u8>, KemError> {
    let mut inside = false;
    let mut b64 = String::new();
    for line in text.lines() {
        let trimmed = line.trim();
        if trimmed == begin {
            inside = true;
            continue;
        }
        if trimmed == end {
            if !inside {
                return Err(KemError::InvalidArmor);
            }
            return base64::engine::general_purpose::STANDARD
                .decode(b64.as_bytes())
                .map_err(|_| KemError::InvalidArmor);
        }
        if inside {
            b64.push_str(trimmed);
        }
    }
    Err(KemError::InvalidArmor)
}

/// Format an ML-KEM-1024 public key as armored text.
pub fn encode_public_key_armor(ek: &[u8]) -> Result<String, KemError> {
    if ek.len() != MLKEM1024_EK_LEN {
        return Err(KemError::InvalidKey);
    }
    Ok(armor_encode(PUB_BEGIN, PUB_END, ek))
}

/// Parse an armored ML-KEM-1024 public key and validate it per FIPS 203.
pub fn decode_public_key_armor(text: &str) -> Result<Vec<u8>, KemError> {
    let bytes = armor_decode(PUB_BEGIN, PUB_END, text)?;
    let arr = Array::try_from(bytes.as_slice()).map_err(|_| KemError::InvalidKey)?;
    let _ = EncapsulationKey::<MlKem1024>::new(&arr).map_err(|_| KemError::InvalidKey)?;
    Ok(bytes)
}

/// Format an ML-KEM-1024 64-byte secret seed as armored text.
pub fn encode_secret_key_armor(seed: &[u8; SEED_LEN]) -> String {
    armor_encode(SEC_BEGIN, SEC_END, seed)
}

/// Parse an armored ML-KEM-1024 64-byte secret seed.
pub fn decode_secret_key_armor(text: &str) -> Result<Zeroizing<[u8; SEED_LEN]>, KemError> {
    let bytes = Zeroizing::new(armor_decode(SEC_BEGIN, SEC_END, text)?);
    let arr: [u8; SEED_LEN] = bytes.as_slice().try_into().map_err(|_| KemError::InvalidKey)?;
    Ok(Zeroizing::new(arr))
}

/// Base64url-encode (no padding) a ciphertext for embedding in method strings.
pub fn encode_ct_b64url(ct: &[u8]) -> String {
    base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(ct)
}

/// Base64url-decode a ciphertext from a method string.
pub fn decode_ct_b64url(s: &str) -> Result<Vec<u8>, KemError> {
    let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(s.as_bytes())
        .map_err(|_| KemError::InvalidCiphertext)?;
    if bytes.len() != MLKEM1024_CT_LEN {
        return Err(KemError::InvalidCiphertext);
    }
    Ok(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mlkem1024_round_trip_and_armor() {
        let (ek, sk) = mlkem1024_keygen().expect("keygen");
        assert_eq!(ek.len(), MLKEM1024_EK_LEN);

        let pub_pem = encode_public_key_armor(&ek).expect("pub armor");
        let sec_pem = encode_secret_key_armor(&sk);
        let ek2 = decode_public_key_armor(&pub_pem).expect("decode pub");
        let sk2 = decode_secret_key_armor(&sec_pem).expect("decode sec");
        assert_eq!(ek, ek2);
        assert_eq!(*sk, *sk2);

        let (ct, ss_enc) = mlkem1024_encapsulate(&ek2).expect("encaps");
        assert_eq!(ct.len(), MLKEM1024_CT_LEN);
        let ss_dec = mlkem1024_decapsulate(&*sk2, &ct).expect("decaps");
        assert_eq!(*ss_enc, *ss_dec);

        // Wrong secret key produces a different shared secret (implicit rejection).
        let (_, other_sk) = mlkem1024_keygen().expect("other keygen");
        let ss_wrong = mlkem1024_decapsulate(&*other_sk, &ct).expect("decaps wrong");
        assert_ne!(*ss_enc, *ss_wrong);
    }

    #[test]
    fn mlkem768_round_trip() {
        let (ek, sk) = mlkem768_keygen().expect("keygen768");
        assert_eq!(ek.len(), MLKEM768_EK_LEN);
        let (ct, ss_enc) = mlkem768_encapsulate(&ek).expect("encaps768");
        assert_eq!(ct.len(), MLKEM768_CT_LEN);
        let ss_dec = mlkem768_decapsulate(&*sk, &ct).expect("decaps768");
        assert_eq!(*ss_enc, *ss_dec);
    }
}
