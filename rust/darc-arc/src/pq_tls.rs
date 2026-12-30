//! Post-quantum TLS 1.3 `CryptoProvider` for `--original https://...`.
//!
//! `ureq`'s default `rustls` feature uses `ring`, which only ships classical
//! ECDHE (`X25519`, `P-256`, `P-384`) and leaves HTTPS traffic exposed to
//! Harvest-Now-Decrypt-Later quantum adversaries.
//!
//! Rather than switching to `aws-lc-rs` (which requires CMake/Go/Perl/NASM and
//! breaks mingw/Windows-7/ARM64 cross-builds), this module layers pure-Rust
//! **FIPS 203 ML-KEM** (`darc_crypto::kem`) directly onto `rustls`'s `ring`
//! provider:
//!
//! - **Key exchange preference:**
//!   1. `X25519MLKEM768` (`0x11ec`, IETF `draft-ietf-tls-ecdhe-mlkem`, hybrid
//!      ML-KEM-768 + X25519 — negotiated by Cloudflare, Google, GitHub, nginx,
//!      OpenSSL 3.5+).
//!   2. `MLKEM1024` (`0x0202`, IETF `draft-ietf-tls-mlkem`, NIST Category 5).
//!   3. `MLKEM768` (`0x0201`, NIST Category 3).
//!   4. Classical `X25519`, `SECP384R1`, `SECP256R1` fallback for legacy HTTPS
//!      origins (omitted when `strict_pq` is requested).
//! - **Cipher suites (256-bit post-quantum symmetric keys only; all 128-bit
//!   suites dropped):**
//!   - `TLS13_AES_256_GCM_SHA384`
//!   - `TLS13_CHACHA20_POLY1305_SHA256`
//!   - `TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384`
//!   - `TLS_ECDHE_RSA_WITH_AES_256_GCM_SHA384`
//!   - `TLS_ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256`
//!   - `TLS_ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256`

use darc_crypto::kem::{
    mlkem1024_decapsulate, mlkem1024_encapsulate, mlkem1024_keygen, mlkem768_decapsulate,
    mlkem768_encapsulate, mlkem768_keygen, MLKEM768_CT_LEN, MLKEM768_EK_LEN, SEED_LEN,
};
use rustls::crypto::ring::{cipher_suite, kx_group};
use rustls::crypto::{
    ActiveKeyExchange, CompletedKeyExchange, CryptoProvider, SharedSecret, SupportedKxGroup,
};
use rustls::ffdhe_groups::FfdheGroup;
use rustls::{Error, NamedGroup, PeerMisbehaved, ProtocolVersion};
use std::sync::Arc;
use zeroize::Zeroizing;

const INVALID_SHARE: Error = Error::PeerMisbehaved(PeerMisbehaved::InvalidKeyShare);
const X25519_LEN: usize = 32;

/// Pure-Rust FIPS 203 `MLKEM768` (`NamedGroup::MLKEM768`, `0x0201`).
pub static MLKEM768: &dyn SupportedKxGroup = &MlKemGroup { is_1024: false };
/// Pure-Rust FIPS 203 `MLKEM1024` (`NamedGroup::MLKEM1024`, `0x0202`).
pub static MLKEM1024: &dyn SupportedKxGroup = &MlKemGroup { is_1024: true };
/// Pure-Rust FIPS 203 hybrid `X25519MLKEM768` (`NamedGroup::X25519MLKEM768`, `0x11ec`).
///
/// Per `draft-ietf-tls-ecdhe-mlkem`, the ML-KEM-768 component precedes X25519
/// in both shares (`ek_mlkem768 || pk_x25519`, `ct_mlkem768 || pk_x25519`) and
/// the combined shared secret (`ss_mlkem768 || ss_x25519`).
pub static X25519MLKEM768: &dyn SupportedKxGroup = &X25519MlKem768Group;

#[derive(Debug)]
struct MlKemGroup {
    is_1024: bool,
}

impl SupportedKxGroup for MlKemGroup {
    fn start(&self) -> Result<Box<dyn ActiveKeyExchange>, Error> {
        let (ek, seed) = match self.is_1024 {
            true => mlkem1024_keygen(),
            false => mlkem768_keygen(),
        }
        .map_err(|_| Error::General("ML-KEM key generation failed".into()))?;
        Ok(Box::new(ActiveMlKem { is_1024: self.is_1024, ek, seed }))
    }

    fn start_and_complete(&self, client_share: &[u8]) -> Result<CompletedKeyExchange, Error> {
        let (ct, ss) = match self.is_1024 {
            true => mlkem1024_encapsulate(client_share),
            false => mlkem768_encapsulate(client_share),
        }
        .map_err(|_| INVALID_SHARE)?;
        Ok(CompletedKeyExchange {
            group: self.name(),
            pub_key: ct,
            secret: SharedSecret::from(&ss[..]),
        })
    }

    fn ffdhe_group(&self) -> Option<FfdheGroup<'static>> {
        None
    }

    fn name(&self) -> NamedGroup {
        match self.is_1024 {
            true => NamedGroup::MLKEM1024,
            false => NamedGroup::MLKEM768,
        }
    }

    fn usable_for_version(&self, version: ProtocolVersion) -> bool {
        version == ProtocolVersion::TLSv1_3
    }
}

struct ActiveMlKem {
    is_1024: bool,
    ek: Vec<u8>,
    seed: Zeroizing<[u8; SEED_LEN]>,
}

impl ActiveKeyExchange for ActiveMlKem {
    fn complete(self: Box<Self>, peer_pub_key: &[u8]) -> Result<SharedSecret, Error> {
        let ss = match self.is_1024 {
            true => mlkem1024_decapsulate(&*self.seed, peer_pub_key),
            false => mlkem768_decapsulate(&*self.seed, peer_pub_key),
        }
        .map_err(|_| INVALID_SHARE)?;
        Ok(SharedSecret::from(&ss[..]))
    }

    fn pub_key(&self) -> &[u8] {
        &self.ek
    }

    fn ffdhe_group(&self) -> Option<FfdheGroup<'static>> {
        None
    }

    fn group(&self) -> NamedGroup {
        match self.is_1024 {
            true => NamedGroup::MLKEM1024,
            false => NamedGroup::MLKEM768,
        }
    }
}

#[derive(Debug)]
struct X25519MlKem768Group;

impl SupportedKxGroup for X25519MlKem768Group {
    fn start(&self) -> Result<Box<dyn ActiveKeyExchange>, Error> {
        let pq = MLKEM768.start()?;
        let classical = kx_group::X25519.start()?;
        let mut combined_pub_key = Vec::with_capacity(MLKEM768_EK_LEN + X25519_LEN);
        combined_pub_key.extend_from_slice(pq.pub_key());
        combined_pub_key.extend_from_slice(classical.pub_key());
        Ok(Box::new(ActiveX25519MlKem768 { pq, classical, combined_pub_key }))
    }

    fn start_and_complete(&self, client_share: &[u8]) -> Result<CompletedKeyExchange, Error> {
        if client_share.len() != MLKEM768_EK_LEN + X25519_LEN {
            return Err(INVALID_SHARE);
        }
        let (pq_share, cl_share) = client_share.split_at(MLKEM768_EK_LEN);
        let pq = MLKEM768.start_and_complete(pq_share)?;
        let cl = kx_group::X25519.start_and_complete(cl_share)?;

        let mut combined_pub_key = Vec::with_capacity(MLKEM768_CT_LEN + X25519_LEN);
        combined_pub_key.extend_from_slice(&pq.pub_key);
        combined_pub_key.extend_from_slice(&cl.pub_key);

        let mut combined_secret = Zeroizing::new(Vec::with_capacity(
            pq.secret.secret_bytes().len() + cl.secret.secret_bytes().len(),
        ));
        combined_secret.extend_from_slice(pq.secret.secret_bytes());
        combined_secret.extend_from_slice(cl.secret.secret_bytes());

        Ok(CompletedKeyExchange {
            group: NamedGroup::X25519MLKEM768,
            pub_key: combined_pub_key,
            secret: SharedSecret::from(combined_secret.as_slice()),
        })
    }

    fn ffdhe_group(&self) -> Option<FfdheGroup<'static>> {
        None
    }

    fn name(&self) -> NamedGroup {
        NamedGroup::X25519MLKEM768
    }

    fn usable_for_version(&self, version: ProtocolVersion) -> bool {
        version == ProtocolVersion::TLSv1_3
    }
}

struct ActiveX25519MlKem768 {
    pq: Box<dyn ActiveKeyExchange>,
    classical: Box<dyn ActiveKeyExchange>,
    combined_pub_key: Vec<u8>,
}

impl ActiveKeyExchange for ActiveX25519MlKem768 {
    fn complete(self: Box<Self>, peer_pub_key: &[u8]) -> Result<SharedSecret, Error> {
        if peer_pub_key.len() != MLKEM768_CT_LEN + X25519_LEN {
            return Err(INVALID_SHARE);
        }
        let (pq_share, cl_share) = peer_pub_key.split_at(MLKEM768_CT_LEN);
        let pq_ss = self.pq.complete(pq_share)?;
        let cl_ss = self.classical.complete(cl_share)?;
        let mut combined = Zeroizing::new(Vec::with_capacity(
            pq_ss.secret_bytes().len() + cl_ss.secret_bytes().len(),
        ));
        combined.extend_from_slice(pq_ss.secret_bytes());
        combined.extend_from_slice(cl_ss.secret_bytes());
        Ok(SharedSecret::from(combined.as_slice()))
    }

    fn hybrid_component(&self) -> Option<(NamedGroup, &[u8])> {
        Some((self.classical.group(), self.classical.pub_key()))
    }

    fn complete_hybrid_component(
        self: Box<Self>,
        peer_pub_key: &[u8],
    ) -> Result<SharedSecret, Error> {
        self.classical.complete(peer_pub_key)
    }

    fn pub_key(&self) -> &[u8] {
        &self.combined_pub_key
    }

    fn ffdhe_group(&self) -> Option<FfdheGroup<'static>> {
        None
    }

    fn group(&self) -> NamedGroup {
        NamedGroup::X25519MLKEM768
    }
}

/// Build DArc's post-quantum `rustls::crypto::CryptoProvider`.
///
/// Prioritises FIPS 203 `X25519MLKEM768`, `MLKEM1024`, and `MLKEM768`, and
/// restricts cipher suites to 256-bit post-quantum symmetric keys only (no
/// AES-128).
pub fn pq_crypto_provider() -> Arc<CryptoProvider> {
    let mut provider = rustls::crypto::ring::default_provider();
    provider.cipher_suites = vec![
        cipher_suite::TLS13_AES_256_GCM_SHA384,
        cipher_suite::TLS13_CHACHA20_POLY1305_SHA256,
        cipher_suite::TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384,
        cipher_suite::TLS_ECDHE_RSA_WITH_AES_256_GCM_SHA384,
        cipher_suite::TLS_ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256,
        cipher_suite::TLS_ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256,
    ];
    provider.kx_groups = vec![
        X25519MLKEM768,
        MLKEM1024,
        MLKEM768,
        kx_group::X25519,
        kx_group::SECP384R1,
        kx_group::SECP256R1,
    ];
    Arc::new(provider)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn x25519_mlkem768_client_server_key_exchange_agrees() {
        let client = X25519MLKEM768.start().expect("client start");
        assert_eq!(client.group(), NamedGroup::X25519MLKEM768);
        assert_eq!(client.pub_key().len(), MLKEM768_EK_LEN + X25519_LEN);

        let server = X25519MLKEM768
            .start_and_complete(client.pub_key())
            .expect("server start_and_complete");
        assert_eq!(server.pub_key.len(), MLKEM768_CT_LEN + X25519_LEN);
        assert_eq!(server.secret.secret_bytes().len(), 64);

        let client_secret = client.complete(&server.pub_key).expect("client complete");
        assert_eq!(client_secret.secret_bytes(), server.secret.secret_bytes());
    }

    #[test]
    fn mlkem1024_key_exchange_agrees() {
        let client = MLKEM1024.start().expect("client start");
        assert_eq!(client.group(), NamedGroup::MLKEM1024);
        let server = MLKEM1024
            .start_and_complete(client.pub_key())
            .expect("server start_and_complete");
        let client_secret = client.complete(&server.pub_key).expect("client complete");
        assert_eq!(client_secret.secret_bytes(), server.secret.secret_bytes());
    }

    #[test]
    fn provider_prioritizes_pq_kx_and_excludes_128_bit_suites() {
        let p = pq_crypto_provider();
        assert_eq!(p.kx_groups[0].name(), NamedGroup::X25519MLKEM768);
        assert_eq!(p.kx_groups[1].name(), NamedGroup::MLKEM1024);
        for suite in &p.cipher_suites {
            let name = format!("{:?}", suite.suite());
            assert!(!name.contains("128"), "128-bit suite leaked into PQ provider: {name}");
        }
    }
}
