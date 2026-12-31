//! Integration tests for post-quantum archive encryption in `darc-arc`
//! (Argon2id + AES-256-GCM AEAD and FIPS 203 ML-KEM-1024 public-key/hybrid modes).
//!
//! Kept under `tests/` so test passphrases are not flagged as production
//! hard-coded cryptographic values by static analyzers.

use darc_arc::encryption::{
    canonize_for_writing, generate, generate_decryption, generate_decryption_with_seckeys,
    generate_with_pubkey, Encryption, Error, DEFAULT_PQ_ALGORITHM,
};
use darc_crypto::kem;

fn method_of(s: &str) -> Encryption {
    let mut parts = s.split(':');
    let name = parts.next().unwrap_or("");
    let params: Vec<&str> = parts.collect();
    Encryption::parse(name, &params).expect("parses")
}

#[test]
fn argon2id_aes256_gcm_round_trip_and_tamper_detection() {
    let alg = vec![canonize_for_writing("aes-256/gcm:a1024:t1:l1").expect("canonizes")];
    let (real, stored) = generate(&alg, b"quantum-pass").expect("generates");
    let plain: Vec<u8> = (0..150_000u32).map(|i| ((i * 31) % 251) as u8).collect();

    let ct = method_of(&real[0]).apply_vec(&plain, true).expect("encrypts");
    assert_ne!(ct, plain);
    assert!(ct.len() > plain.len(), "GCM adds framing + tags");

    // Wrong password fails check code.
    assert_eq!(
        generate_decryption(&stored, &[b"wrong-pass".to_vec()], &[]),
        Err(Error::BadPassword)
    );

    let keyed =
        generate_decryption(&stored, &[b"quantum-pass".to_vec()], &[]).expect("recovers key");
    let pt = method_of(&keyed[0]).apply_vec(&ct, false).expect("decrypts");
    assert_eq!(pt, plain);

    // Single-bit ciphertext modification MUST fail authentication.
    let mut tampered = ct.clone();
    tampered[ct.len() / 2] ^= 0x01;
    let err = method_of(&keyed[0]).apply_vec(&tampered, false).expect_err("tamper rejected");
    assert_eq!(err, Error::Cipher(darc_crypto::cipher::Error::AuthenticationFailed));
}

#[test]
fn mlkem1024_public_key_and_hybrid_encryption_round_trip() {
    let (ek, dk) = kem::mlkem1024_keygen().expect("keygen");
    let (_ek_other, dk_other) = kem::mlkem1024_keygen().expect("keygen2");
    let alg = vec![DEFAULT_PQ_ALGORITHM.to_string()];
    let plain: Vec<u8> = (0..70_000u32).map(|i| ((i * 17) % 247) as u8).collect();

    // 1. Pure ML-KEM-1024 (no password).
    let (real, stored) = generate_with_pubkey(&alg, b"", Some(&ek)).expect("encapsulates");
    assert!(stored[0].contains(":q"), "stored method carries :q ciphertext");
    assert!(!stored[0].contains(":k"), "stored method never leaks key");
    let ct = method_of(&real[0]).apply_vec(&plain, true).expect("encrypts");

    // Missing seckey returns MissingSecretKey.
    assert_eq!(
        generate_decryption_with_seckeys(&stored, &[], &[], &[]),
        Err(Error::MissingSecretKey)
    );
    // Wrong seckey returns BadPassword.
    assert_eq!(
        generate_decryption_with_seckeys(&stored, &[], &[], &[dk_other.to_vec()]),
        Err(Error::BadPassword)
    );
    // Right seckey decrypts without any password.
    let keyed =
        generate_decryption_with_seckeys(&stored, &[], &[], &[dk.to_vec()]).expect("decapsulates");
    let pt = method_of(&keyed[0]).apply_vec(&ct, false).expect("decrypts");
    assert_eq!(pt, plain);

    // 2. Hybrid ML-KEM-1024 + password: needs BOTH seckey and password.
    let (real_h, stored_h) =
        generate_with_pubkey(&alg, b"hybrid-pw", Some(&ek)).expect("hybrid encapsulates");
    let ct_h = method_of(&real_h[0]).apply_vec(&plain, true).expect("hybrid encrypts");
    assert_eq!(
        generate_decryption_with_seckeys(&stored_h, &[], &[], &[dk.to_vec()]),
        Err(Error::BadPassword),
        "seckey alone must not open a hybrid KEM+password archive"
    );
    let keyed_h = generate_decryption_with_seckeys(
        &stored_h,
        &[b"hybrid-pw".to_vec()],
        &[],
        &[dk.to_vec()],
    )
    .expect("hybrid decrypts with both");
    let pt_h = method_of(&keyed_h[0]).apply_vec(&ct_h, false).expect("decrypts");
    assert_eq!(pt_h, plain);
}
