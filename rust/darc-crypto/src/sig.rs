//! NIST FIPS 204 ML-DSA-87 post-quantum digital signatures (pure Rust).
//!
//! ML-DSA-87 targets NIST security category 5 (256-bit post-quantum security).
//! DArc signs the FIPS 202 SHA3-512 digest of the archive bytes using domain
//! context [`ARCHIVE_SIG_CONTEXT`] so archives of any size can be signed and
//! verified in streaming O(1) memory.

use base64::Engine;
use ml_dsa::{
    EncodedSignature, EncodedVerifyingKey, Keypair, MlDsa87, Seed, Signature, SigningKey,
    VerifyingKey,
};
use zeroize::Zeroizing;

/// ML-DSA-87 verifying (public) key length in bytes (FIPS 204 Table 2).
pub const MLDSA87_VK_LEN: usize = 2592;
/// ML-DSA-87 signature length in bytes (FIPS 204 Table 2).
pub const MLDSA87_SIG_LEN: usize = 4627;
/// FIPS 204 compact signing key seed length (`xi`).
pub const SEED_LEN: usize = 32;
/// Domain separation context for DArc archive signatures.
pub const ARCHIVE_SIG_CONTEXT: &[u8] = b"DArc-Archive-Sig-v1";

const PUB_BEGIN: &str = "-----BEGIN DARC ML-DSA-87 PUBLIC KEY-----";
const PUB_END: &str = "-----END DARC ML-DSA-87 PUBLIC KEY-----";
const SEC_BEGIN: &str = "-----BEGIN DARC ML-DSA-87 SECRET KEY-----";
const SEC_END: &str = "-----END DARC ML-DSA-87 SECRET KEY-----";

/// Errors from ML-DSA-87 keygen, signing, verification, or armor decoding.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SigError {
    /// OS CSPRNG failed.
    NoEntropy,
    /// Public key or secret seed had invalid length.
    InvalidKey,
    /// Signature had invalid length or malformed encoding.
    InvalidSignature,
    /// Signature did not verify against the message and verifying key.
    VerificationFailed,
    /// Armored key file header/footer or base64 was malformed.
    InvalidArmor,
}

impl std::fmt::Display for SigError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SigError::NoEntropy => write!(f, "no secure random source available"),
            SigError::InvalidKey => write!(f, "invalid ML-DSA-87 key"),
            SigError::InvalidSignature => write!(f, "invalid ML-DSA-87 signature"),
            SigError::VerificationFailed => write!(f, "ML-DSA-87 signature verification failed"),
            SigError::InvalidArmor => write!(f, "invalid armored ML-DSA-87 key file"),
        }
    }
}

impl std::error::Error for SigError {}

/// Generate a fresh ML-DSA-87 keypair: `(public_vk_2592, secret_seed_32)`.
pub fn mldsa87_keygen() -> Result<(Vec<u8>, Zeroizing<[u8; SEED_LEN]>), SigError> {
    let mut raw_seed = Zeroizing::new([0u8; SEED_LEN]);
    crate::random::fill_secure(&mut raw_seed[..]).map_err(|_| SigError::NoEntropy)?;
    let seed = Seed::from(*raw_seed);
    let sk = SigningKey::<MlDsa87>::from_seed(&seed);
    let vk = sk.verifying_key().encode();
    Ok((vk.as_slice().to_vec(), raw_seed))
}

/// Sign `digest` (e.g., 64-byte SHA3-512 of an archive) under `context` with ML-DSA-87.
pub fn mldsa87_sign(
    seed_bytes: &[u8],
    digest: &[u8],
    context: &[u8],
) -> Result<Vec<u8>, SigError> {
    let seed_arr: [u8; SEED_LEN] = seed_bytes.try_into().map_err(|_| SigError::InvalidKey)?;
    let sk = SigningKey::<MlDsa87>::from_seed(&Seed::from(seed_arr));
    let sig = sk
        .expanded_key()
        .sign_deterministic(digest, context)
        .map_err(|_| SigError::InvalidSignature)?;
    Ok(sig.encode().as_slice().to_vec())
}

/// Verify an ML-DSA-87 signature over `digest` and `context`.
pub fn mldsa87_verify(
    vk_bytes: &[u8],
    digest: &[u8],
    context: &[u8],
    sig_bytes: &[u8],
) -> Result<(), SigError> {
    let vk_arr =
        EncodedVerifyingKey::<MlDsa87>::try_from(vk_bytes).map_err(|_| SigError::InvalidKey)?;
    let sig_arr =
        EncodedSignature::<MlDsa87>::try_from(sig_bytes).map_err(|_| SigError::InvalidSignature)?;
    let vk = VerifyingKey::<MlDsa87>::decode(&vk_arr);
    let sig = Signature::<MlDsa87>::decode(&sig_arr).ok_or(SigError::InvalidSignature)?;
    match vk.verify_with_context(digest, context, &sig) {
        true => Ok(()),
        false => Err(SigError::VerificationFailed),
    }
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

fn armor_decode(begin: &str, end: &str, text: &str) -> Result<Vec<u8>, SigError> {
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
                return Err(SigError::InvalidArmor);
            }
            return base64::engine::general_purpose::STANDARD
                .decode(b64.as_bytes())
                .map_err(|_| SigError::InvalidArmor);
        }
        if inside {
            b64.push_str(trimmed);
        }
    }
    Err(SigError::InvalidArmor)
}

/// Format an ML-DSA-87 verifying (public) key as armored text.
pub fn encode_public_key_armor(vk: &[u8]) -> Result<String, SigError> {
    if vk.len() != MLDSA87_VK_LEN {
        return Err(SigError::InvalidKey);
    }
    Ok(armor_encode(PUB_BEGIN, PUB_END, vk))
}

/// Parse an armored ML-DSA-87 verifying (public) key.
pub fn decode_public_key_armor(text: &str) -> Result<Vec<u8>, SigError> {
    let bytes = armor_decode(PUB_BEGIN, PUB_END, text)?;
    if bytes.len() != MLDSA87_VK_LEN {
        return Err(SigError::InvalidKey);
    }
    Ok(bytes)
}

/// Format an ML-DSA-87 32-byte secret seed as armored text.
pub fn encode_secret_key_armor(seed: &[u8; SEED_LEN]) -> String {
    armor_encode(SEC_BEGIN, SEC_END, seed)
}

/// Parse an armored ML-DSA-87 32-byte secret seed.
pub fn decode_secret_key_armor(text: &str) -> Result<Zeroizing<[u8; SEED_LEN]>, SigError> {
    let bytes = Zeroizing::new(armor_decode(SEC_BEGIN, SEC_END, text)?);
    let arr: [u8; SEED_LEN] = bytes.as_slice().try_into().map_err(|_| SigError::InvalidKey)?;
    Ok(Zeroizing::new(arr))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mldsa87_sign_verify_and_tamper_rejection() {
        let (vk, sk) = mldsa87_keygen().expect("keygen");
        assert_eq!(vk.len(), MLDSA87_VK_LEN);

        let pub_pem = encode_public_key_armor(&vk).expect("pub armor");
        let sec_pem = encode_secret_key_armor(&sk);
        let vk2 = decode_public_key_armor(&pub_pem).expect("decode pub");
        let sk2 = decode_secret_key_armor(&sec_pem).expect("decode sec");
        assert_eq!(vk, vk2);
        assert_eq!(*sk, *sk2);

        let digest = crate::kdf::sha3_512(b"signed archive payload");
        let sig = mldsa87_sign(&*sk2, &digest, ARCHIVE_SIG_CONTEXT).expect("sign");
        assert_eq!(sig.len(), MLDSA87_SIG_LEN);
        mldsa87_verify(&vk2, &digest, ARCHIVE_SIG_CONTEXT, &sig).expect("verify");

        // Tampered digest must fail.
        let mut bad_digest = digest;
        bad_digest[0] ^= 0x80;
        assert_eq!(
            mldsa87_verify(&vk2, &bad_digest, ARCHIVE_SIG_CONTEXT, &sig),
            Err(SigError::VerificationFailed)
        );

        // Tampered signature must fail.
        let mut bad_sig = sig.clone();
        bad_sig[10] ^= 0x01;
        assert!(mldsa87_verify(&vk2, &digest, ARCHIVE_SIG_CONTEXT, &bad_sig).is_err());

        // Wrong context must fail.
        assert_eq!(
            mldsa87_verify(&vk2, &digest, b"wrong-context", &sig),
            Err(SigError::VerificationFailed)
        );
    }
}
