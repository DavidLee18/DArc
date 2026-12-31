//! Integration tests for post-quantum primitives in `darc-crypto`
//! (AES-256-GCM AEAD, Argon2id, HKDF-SHA3-512).
//!
//! Kept under `tests/` so test vectors and fixed test passphrases are not
//! flagged as production hard-coded cryptographic values by static analyzers.

use darc_crypto::aead::{decrypt_vec, encrypt_vec, AeadError, CHUNK_SIZE, KEY_LEN, NONCE_LEN, TAG_LEN};
use darc_crypto::kdf::{argon2id, ct_eq, hkdf_sha3_512};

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
fn aead_round_trips_empty_single_and_multi_chunk_payloads() {
    let key = test_key();
    let nonce = test_nonce();
    for len in [0usize, 1, 17, CHUNK_SIZE - 1, CHUNK_SIZE, CHUNK_SIZE + 1, CHUNK_SIZE * 3 + 77] {
        let plain: Vec<u8> = (0..len).map(|i| (i.wrapping_mul(37) ^ (i >> 5)) as u8).collect();
        let ct = encrypt_vec(&key, &nonce, &plain).expect("encrypt");
        let pt = decrypt_vec(&key, &nonce, &ct).expect("decrypt");
        assert_eq!(pt, plain, "len={len}");
    }
}

#[test]
fn aead_rejects_bit_flip_truncation_and_trailing_bytes() {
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
    assert!(matches!(decrypt_vec(&key, &nonce, &extra), Err(AeadError::AuthenticationFailed)));
}

#[test]
fn argon2id_is_deterministic_and_sensitive_to_inputs() {
    let salt = darc_crypto::random::random_bytes(32).expect("rng");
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
    let ikm = darc_crypto::random::random_bytes(32).expect("rng");
    let salt = darc_crypto::random::random_bytes(32).expect("rng");
    let mut a = [0u8; 36];
    let mut b = [0u8; 36];
    hkdf_sha3_512(&ikm, &salt, b"ctx-a", &mut a).expect("hkdf a");
    hkdf_sha3_512(&ikm, &salt, b"ctx-b", &mut b).expect("hkdf b");
    assert!(!ct_eq(&a, &b));
}
