//! Encryption as a link in the compression chain — `Encryption.hs` and
//! `Compression/_Encryption/C_Encryption.cpp`.
//!
//! DArc does not have an "encrypted archive" flag. `-p` appends an encryption
//! *method* to whatever compression chain a block already had, so a block
//! packed with `lzma:1mb:mf=BT4` becomes
//! `lzma:1mb:mf=BT4+aes-256/ctr:n1000:r0:s…:c…:i…`, and everything that walks a
//! chain walks this one unchanged.
//!
//! ## Two strings, not one
//!
//! `generateEncryption` (`Encryption.hs:36`) returns a *pair* of chains for
//! each block:
//!
//! * the **real** chain, carrying `:k<key>:i<iv>` — used to drive the cipher
//!   and never written anywhere;
//! * the **stored** chain, carrying `:s<salt>:c<code>:i<iv>` — written into the
//!   archive, and deliberately missing the key.
//!
//! Confusing the two is the failure that matters here: storing the real chain
//! would put the key in the archive next to the ciphertext. The types below
//! keep them apart by construction — [`generate`] hands back both and the
//! caller has to choose, and [`Encryption::show_stored`] cannot emit a key.
//!
//! ## Why there is no byte-identity test for this
//!
//! The salt and the IV are freshly random per block, so two runs over the same
//! input produce different archives by design — the acceptance bar used
//! everywhere else in this port does not exist here. What replaces it is
//! *cross-decryption*: an archive this code writes must open with the reference
//! build, and one the reference writes must open with this code. See
//! `rust/difftest/arc-crypt-check.sh`.

use darc_crypto::aead;
use darc_crypto::cipher::{apply_in_place, Cipher, Mode};
use darc_crypto::kdf::{
    argon2id, ct_eq, hkdf_sha3_512, ARGON2_DEFAULT_LANES, ARGON2_DEFAULT_MEM_KIB,
    ARGON2_DEFAULT_TIME,
};
use darc_crypto::kem;
use zeroize::Zeroizing;

/// The check code stored beside the salt for legacy PBKDF2 blocks:
/// `checkCodeSize = 2` (`Encryption.hs:43`).
const CHECK_CODE_SIZE: usize = 2;

/// Check code size for post-quantum Argon2id and ML-KEM-1024 blocks (4 bytes =
/// 32 bits; full authenticity is enforced by the AES-256-GCM tag).
const PQ_CHECK_CODE_SIZE: usize = 4;

/// Default post-quantum encryption method for newly created encrypted archives:
/// chunked AES-256-GCM AEAD with Argon2id (64 MiB, 3 iterations, 1 lane) and
/// strict hex encoding (`:h1`).
pub const DEFAULT_PQ_ALGORITHM: &str = "aes-256/gcm:a65536:t3:l1:h1";

/// Domain separation label for ML-KEM-1024 + optional password key derivation.
const MLKEM_KDF_INFO: &[u8] = b"DArc-MLKEM1024-KDF-v1";

/// `MAXKEYSIZE*2+1` (`C_Encryption.h:4`) as `strncopy` bounds it: the field
/// holds 128 characters and a NUL, so a longer hex value in a method string is
/// truncated rather than rejected.
const MAX_HEX_LEN: usize = 128;

/// Key derivation or encapsulation mechanism carried by an encryption link.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Kdf {
    /// PBKDF2-HMAC-SHA512 (`:n<iterations>`).
    Pbkdf2 { iterations: u32 },
    /// Memory-hard Argon2id (`:a<mem_kib>:t<time>:l<lanes>`).
    Argon2id { mem_kib: u32, time: u32, lanes: u32 },
    /// NIST FIPS 203 ML-KEM-1024 public-key encapsulation (`:q<b64url>`),
    /// optionally hybridised with a password/keyfile via HKDF-SHA3-512.
    MlKem1024 { ct_b64: String },
}

/// A parsed encryption method.
///
/// The four hex fields are kept as **strings, not bytes**, because the C keeps
/// them as `char[]` and `ShowCompressionMethod` prints them back verbatim. A
/// method string that carried odd-length or upper-case hex would round-trip
/// through the C unchanged, and so does this.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Encryption {
    pub cipher: Cipher,
    pub mode: Mode,
    /// Key length in bytes. `parse_ENCRYPTION` resolves an absent or zero
    /// `-NNN` to the cipher's maximum here, so this is never 0.
    pub key_size: usize,
    /// IV/nonce length in bytes: 12 for GCM, cipher block length for CTR/CFB.
    pub iv_size: usize,
    /// Active key derivation / encapsulation mode.
    pub kdf: Kdf,
    /// Legacy PBKDF2 iteration count (equals `iterations` when `kdf` is
    /// `Kdf::Pbkdf2`, otherwise `0`).
    pub num_iterations: u32,
    pub rounds: u32,
    /// `:h1` — the key and IV are real hexadecimal.
    ///
    /// **False by default, and that default is load-bearing.** A method string
    /// read from an archive that says nothing about its hex decoding is an
    /// archive written before the parameter existed, and it has to keep being
    /// read the old way. New archives get `:h1` from the command line
    /// (`Cmdline.hs`'s `addHexFix`), never from a default here.
    pub hex_fix: bool,
    pub key: String,
    pub iv: String,
    pub salt: String,
    pub code: String,
}

/// What stopped an encrypted block being produced or read.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    /// The method string is not a valid encryption method.
    BadMethod(String),
    /// No password matched the stored check code. The archive is fine; the
    /// password is not — which is `BAD_PASSWORD`, not a corruption report.
    BadPassword,
    /// The block is encrypted with ML-KEM-1024 and no `--seckey` was provided.
    MissingSecretKey,
    /// The cipher refused the key or IV the method string carried, or AEAD
    /// authentication failed.
    Cipher(darc_crypto::cipher::Error),
    /// Secure random bytes were unavailable, so no salt or IV could be made.
    /// Falling back to anything weaker would silently produce an archive whose
    /// key is guessable, so this is fatal rather than degraded.
    NoEntropy,
    /// A hex field in the encryption method is not hexadecimal, or has an odd
    /// number of digits.
    BadHex { field: &'static str, value: String },
    /// ML-KEM-1024 encapsulation or decapsulation failed.
    Kem(String),
    /// An I/O error while streaming ciphertext or plaintext.
    Io(String),
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::BadMethod(m) => write!(f, "bad name or parameters in encryption algorithm {m}"),
            Error::BadPassword => write!(f, "wrong password or secret key"),
            Error::MissingSecretKey => {
                write!(f, "archive is encrypted with ML-KEM-1024; supply --seckey=<file>")
            }
            Error::Cipher(e) => write!(f, "{e}"),
            Error::NoEntropy => write!(f, "no secure random source available"),
            Error::BadHex { field, value } => {
                write!(f, "the {field} in the encryption method is not valid hex: {value:?}")
            }
            Error::Kem(msg) => write!(f, "ML-KEM-1024 error: {msg}"),
            Error::Io(msg) => write!(f, "{msg}"),
        }
    }
}

impl std::error::Error for Error {}

/// `encode16` (`Utils.hs:577`) — lower-case, two digits per byte.
pub fn encode16(bytes: &[u8]) -> String {
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes {
        s.push(char::from_digit(u32::from(b >> 4), 16).unwrap_or('0'));
        s.push(char::from_digit(u32::from(b & 15), 16).unwrap_or('0'));
    }
    s
}

/// `decode16` (`Utils.hs:582`) — pairs of hex digits, **strictly**.
///
/// This is the strict decoder only. [`decode16_broken`] must keep every one of
/// its bugs, because it is the only thing that can read an archive written
/// before `:h1`.
pub fn decode16(s: &str) -> Option<Vec<u8>> {
    let chars: Vec<char> = s.chars().collect();
    if chars.len() % 2 != 0 {
        return None;
    }
    let mut out = Vec::with_capacity(chars.len() / 2);
    for pair in chars.chunks_exact(2) {
        let (hi, lo) = (pair[0].to_digit(16)?, pair[1].to_digit(16)?);
        // Both are nibbles, so this is bounded by 0xFF.
        out.push((hi * 16 + lo) as u8);
    }
    Some(out)
}

/// The **broken** decoder every archive written before the `:h1` parameter
/// existed needs — `char2int` (`Common.h:594`), now `char2int_broken`.
///
/// **This is kept only to read old archives.** New ones carry `:h1` and use
/// [`decode16`], which is real hexadecimal. See [`Encryption::hex_fix`].
pub fn decode16_broken(s: &str) -> Vec<u8> {
    fn char2int(c: char) -> u8 {
        match c.is_ascii_digit() {
            true => (c as u8) - b'0',
            // `tolower(c) - 'a'`, wrapping exactly as the C's int arithmetic
            // would for anything outside a-f.
            false => (c.to_ascii_lowercase() as u8).wrapping_sub(b'a'),
        }
    }
    // `for(; src[0] && src[1]; src+=2)` -- pairs, and a trailing odd character
    // is dropped.
    let chars: Vec<char> = s.chars().collect();
    chars
        .chunks_exact(2)
        .map(|p| char2int(p[0]).wrapping_mul(16).wrapping_add(char2int(p[1])))
        .collect()
}

/// `split(str, c, parts, 3)` (`Common.cpp:130`) with a three-slot result array:
/// it splits at the **first** separator only and leaves the rest whole. So
/// `aes/ctr/x` has mode `"ctr/x"`, which `find_mode` then rejects — the string
/// is refused rather than quietly read as `aes/ctr`.
fn split_once_c(s: &str, sep: char) -> (&str, Option<&str>) {
    match s.split_once(sep) {
        Some((head, tail)) => (head, Some(tail)),
        None => (s, None),
    }
}

fn map_aead_error(e: aead::AeadError, key_len: usize, iv_len: usize) -> Error {
    match e {
        aead::AeadError::InvalidKeyOrNonce => {
            if key_len != aead::KEY_LEN {
                Error::Cipher(darc_crypto::cipher::Error::KeyLength(key_len))
            } else {
                Error::Cipher(darc_crypto::cipher::Error::IvLength {
                    got: iv_len,
                    want: aead::NONCE_LEN,
                })
            }
        }
        aead::AeadError::AuthenticationFailed => {
            Error::Cipher(darc_crypto::cipher::Error::AuthenticationFailed)
        }
        aead::AeadError::Io(io) => Error::Io(io.to_string()),
    }
}

impl Encryption {
    /// `parse_ENCRYPTION` (`C_Encryption.cpp:161`), extended with post-quantum
    /// modes (`gcm`), Argon2id (`:a`, `:t`, `:l`), and ML-KEM-1024 (`:q`).
    ///
    /// `None` means "this is not an encryption method", which is exactly what
    /// the C returns and what makes the caller try the next parser.
    pub fn parse(name: &str, params: &[&str]) -> Option<Encryption> {
        // The C splits on '/' first, which writes a NUL over the separator, so
        // the '-' split that follows only ever sees the part before it.
        let (head, mode_part) = split_once_c(name, '/');
        let mode = match mode_part {
            None => Mode::Ctr,
            Some(m) => Mode::from_name(m)?,
        };
        let (cipher_name, key_bits) = split_once_c(head, '-');
        let cipher = Cipher::from_name(cipher_name)?;
        if mode == Mode::Gcm && cipher != Cipher::Aes {
            return None;
        }
        // Integer division, and before the zero test: `aes-4` is 4/8 = 0, which
        // then means "the default", not a half-byte key.
        let key_size = match key_bits {
            None => 0,
            Some(bits) => (crate::method::parse_int(bits)? / 8) as usize,
        };
        let iv_size = match mode {
            Mode::Gcm => aead::NONCE_LEN,
            Mode::Ctr | Mode::Cfb => cipher.block_length(),
        };

        let mut p = Encryption {
            cipher,
            mode,
            key_size: match key_size {
                0 => cipher.max_key_length(),
                n => n,
            },
            iv_size,
            kdf: Kdf::Pbkdf2 { iterations: 210_000 },
            num_iterations: 210_000,
            rounds: 0,
            hex_fix: false,
            key: String::new(),
            iv: String::new(),
            salt: String::new(),
            code: String::new(),
        };

        for param in params {
            let mut chars = param.chars();
            let tag = chars.next()?; // an empty parameter hits `default: error=1`
            let value = chars.as_str();
            match tag {
                'k' => p.key = truncate_hex(value),
                'i' => p.iv = truncate_hex(value),
                's' => p.salt = truncate_hex(value),
                'c' => p.code = truncate_hex(value),
                'n' => {
                    let iters = crate::method::parse_int(value)?;
                    p.num_iterations = iters;
                    p.kdf = Kdf::Pbkdf2 { iterations: iters };
                }
                'a' => {
                    let mem_kib = crate::method::parse_int(value)?;
                    p.num_iterations = 0;
                    p.kdf = match p.kdf {
                        Kdf::Argon2id { time, lanes, .. } => {
                            Kdf::Argon2id { mem_kib, time, lanes }
                        }
                        Kdf::Pbkdf2 { .. } | Kdf::MlKem1024 { .. } => Kdf::Argon2id {
                            mem_kib,
                            time: ARGON2_DEFAULT_TIME,
                            lanes: ARGON2_DEFAULT_LANES,
                        },
                    };
                }
                't' => {
                    let time = crate::method::parse_int(value)?;
                    p.num_iterations = 0;
                    p.kdf = match p.kdf {
                        Kdf::Argon2id { mem_kib, lanes, .. } => {
                            Kdf::Argon2id { mem_kib, time, lanes }
                        }
                        Kdf::Pbkdf2 { .. } | Kdf::MlKem1024 { .. } => Kdf::Argon2id {
                            mem_kib: ARGON2_DEFAULT_MEM_KIB,
                            time,
                            lanes: ARGON2_DEFAULT_LANES,
                        },
                    };
                }
                'l' => {
                    let lanes = crate::method::parse_int(value)?;
                    p.num_iterations = 0;
                    p.kdf = match p.kdf {
                        Kdf::Argon2id { mem_kib, time, .. } => {
                            Kdf::Argon2id { mem_kib, time, lanes }
                        }
                        Kdf::Pbkdf2 { .. } | Kdf::MlKem1024 { .. } => Kdf::Argon2id {
                            mem_kib: ARGON2_DEFAULT_MEM_KIB,
                            time: ARGON2_DEFAULT_TIME,
                            lanes,
                        },
                    };
                }
                // ML-KEM-1024 ciphertext (base64url, ~2091 chars — must NOT be
                // truncated by `truncate_hex`).
                'q' => {
                    p.num_iterations = 0;
                    p.kdf = Kdf::MlKem1024 { ct_b64: value.to_string() };
                }
                'r' => p.rounds = crate::method::parse_int(value)?,
                // Any non-zero value means corrected, as `hexfix?…` in the C
                // tests it. A build without this case refuses the whole string,
                // which is the intended way for an old build to fail.
                'h' => p.hex_fix = crate::method::parse_int(value)? != 0,
                _ => return None,
            }
        }
        Some(p)
    }

    /// `ShowCompressionMethod` (`C_Encryption.cpp:143`) — the canonical form.
    pub fn show(&self) -> String {
        let mut s = self.algorithm_prefix();
        for (tag, value) in [("k", &self.key), ("i", &self.iv), ("s", &self.salt), ("c", &self.code)]
        {
            if !value.is_empty() {
                s.push(':');
                s.push_str(tag);
                s.push_str(value);
            }
        }
        s
    }

    /// The chain entry written **into the archive**: salt, check code and IV,
    /// and structurally no key.
    pub fn show_stored(&self) -> String {
        format!(
            "{}:s{}:c{}:i{}",
            self.algorithm_prefix(),
            self.salt,
            self.code,
            self.iv
        )
    }

    /// The chain entry that actually **drives the cipher**: key and IV.
    /// Never written to the archive.
    pub fn show_real(&self) -> String {
        let h = match self.hex_fix {
            true => ":h1",
            false => "",
        };
        match &self.kdf {
            Kdf::MlKem1024 { .. } => {
                // Omit the 2091-byte `:q` ciphertext from the ephemeral in-memory
                // real chain since the symmetric key is already derived.
                format!(
                    "{}-{}/{}:r{}{}:k{}:i{}",
                    self.cipher.name(),
                    self.key_size * 8,
                    self.mode.name(),
                    self.rounds,
                    h,
                    self.key,
                    self.iv
                )
            }
            Kdf::Pbkdf2 { .. } | Kdf::Argon2id { .. } => {
                format!("{}:k{}:i{}", self.algorithm_prefix(), self.key, self.iv)
            }
        }
    }

    /// The canonical algorithm with no key material — what `-ae` normalises to
    /// and what both of the above are built on.
    fn algorithm_prefix(&self) -> String {
        let h = match self.hex_fix {
            true => ":h1",
            false => "",
        };
        let kdf_part = match &self.kdf {
            Kdf::Pbkdf2 { iterations } => format!(":n{iterations}"),
            Kdf::Argon2id { mem_kib, time, lanes } => format!(":a{mem_kib}:t{time}:l{lanes}"),
            Kdf::MlKem1024 { ct_b64 } => match ct_b64.is_empty() {
                true => String::new(),
                false => format!(":q{ct_b64}"),
            },
        };
        format!(
            "{}-{}/{}{}:r{}{}",
            self.cipher.name(),
            self.key_size * 8,
            self.mode.name(),
            kdf_part,
            self.rounds,
            h
        )
    }

    fn decode_key_iv(&self) -> Result<(Zeroizing<Vec<u8>>, Vec<u8>), Error> {
        match self.hex_fix {
            true => Ok((
                Zeroizing::new(
                    decode16(&self.key)
                        .ok_or_else(|| Error::BadHex { field: "key", value: self.key.clone() })?,
                ),
                decode16(&self.iv)
                    .ok_or_else(|| Error::BadHex { field: "IV", value: self.iv.clone() })?,
            )),
            false => Ok((Zeroizing::new(decode16_broken(&self.key)), decode16_broken(&self.iv))),
        }
    }

    /// Encrypt or decrypt a block in place (for length-preserving CTR/CFB modes).
    pub fn apply(&self, data: &mut [u8], encrypting: bool) -> Result<(), Error> {
        let (key, iv) = self.decode_key_iv()?;
        apply_in_place(self.cipher, self.mode, &key, &iv, encrypting, data).map_err(Error::Cipher)
    }

    /// Encrypt or decrypt an in-memory block, supporting both length-preserving
    /// CTR/CFB and expanding AES-256-GCM AEAD.
    pub fn apply_vec(&self, data: &[u8], encrypting: bool) -> Result<Vec<u8>, Error> {
        let (key, iv) = self.decode_key_iv()?;
        match self.mode {
            Mode::Gcm => {
                if self.cipher != Cipher::Aes {
                    return Err(Error::Cipher(darc_crypto::cipher::Error::UnsupportedMode));
                }
                match encrypting {
                    true => aead::encrypt_vec(&key, &iv, data)
                        .map_err(|e| map_aead_error(e, key.len(), iv.len())),
                    false => aead::decrypt_vec(&key, &iv, data)
                        .map_err(|e| map_aead_error(e, key.len(), iv.len())),
                }
            }
            Mode::Ctr | Mode::Cfb => {
                let mut buf = data.to_vec();
                apply_in_place(self.cipher, self.mode, &key, &iv, encrypting, &mut buf)
                    .map_err(Error::Cipher)?;
                Ok(buf)
            }
        }
    }

    /// Streaming version of [`Encryption::apply_vec`], supporting CTR, CFB, and
    /// chunked AES-256-GCM AEAD.
    pub fn apply_stream(
        &self,
        reader: &mut dyn std::io::Read,
        writer: &mut dyn std::io::Write,
        encrypting: bool,
    ) -> Result<(), Error> {
        let (key, iv) = self.decode_key_iv()?;
        darc_crypto::cipher::apply_stream(
            self.cipher,
            self.mode,
            &key,
            &iv,
            encrypting,
            reader,
            writer,
        )
        .map_err(|e| match e {
            darc_crypto::cipher::StreamError::Cipher(c) => Error::Cipher(c),
            darc_crypto::cipher::StreamError::Io(io) => Error::Io(io.to_string()),
        })
    }

    /// Derive key and check code according to [`Encryption::kdf`] (PBKDF2 or Argon2id).
    pub fn derive_key(
        &self,
        password: &[u8],
        salt: &[u8],
        check_code_size: usize,
    ) -> (Zeroizing<Vec<u8>>, Vec<u8>) {
        let mut out = Zeroizing::new(vec![0u8; self.key_size + check_code_size]);
        match &self.kdf {
            Kdf::Pbkdf2 { iterations } => {
                let _ = darc_crypto::pbkdf2_hmac_sha512(password, salt, *iterations, &mut out);
            }
            Kdf::Argon2id { mem_kib, time, lanes } => {
                let _ = argon2id(password, salt, *mem_kib, *time, *lanes, &mut out);
            }
            Kdf::MlKem1024 { .. } => {
                // ML-KEM-1024 derivation requires the decapsulated shared secret;
                // callers use `derive_kem_key` instead.
            }
        }
        let code = out[self.key_size..].to_vec();
        let mut key = Zeroizing::new(Vec::with_capacity(self.key_size));
        key.extend_from_slice(&out[..self.key_size]);
        (key, code)
    }

    /// Derive key and check code from an ML-KEM-1024 shared secret plus optional
    /// password/keyfile bytes using FIPS 202 HKDF-SHA3-512.
    fn derive_kem_key(
        &self,
        shared_secret: &[u8; kem::SHARED_SECRET_LEN],
        password: &[u8],
        salt: &[u8],
        check_code_size: usize,
    ) -> Result<(Zeroizing<Vec<u8>>, Vec<u8>), Error> {
        let mut ikm = Zeroizing::new(Vec::with_capacity(shared_secret.len() + password.len()));
        ikm.extend_from_slice(shared_secret);
        ikm.extend_from_slice(password);
        let mut out = Zeroizing::new(vec![0u8; self.key_size + check_code_size]);
        hkdf_sha3_512(&ikm, salt, MLKEM_KDF_INFO, &mut out)
            .map_err(|_| Error::Kem("HKDF-SHA3-512 output length invalid".into()))?;
        let code = out[self.key_size..].to_vec();
        let mut key = Zeroizing::new(Vec::with_capacity(self.key_size));
        key.extend_from_slice(&out[..self.key_size]);
        Ok((key, code))
    }

    /// Check code length to write for this KDF.
    fn write_check_code_size(&self) -> usize {
        match self.kdf {
            Kdf::Pbkdf2 { .. } => CHECK_CODE_SIZE,
            Kdf::Argon2id { .. } | Kdf::MlKem1024 { .. } => PQ_CHECK_CODE_SIZE,
        }
    }
}

/// `strncopy(dst, src, MAXKEYSIZE*2+1)` — a longer value is truncated, not an
/// error. Faithful because a truncated key still *decrypts something*, and a
/// port that rejected the string instead would refuse an archive the C reads.
fn truncate_hex(value: &str) -> String {
    match value.char_indices().nth(MAX_HEX_LEN) {
        Some((byte_index, _)) => value[..byte_index].to_string(),
        None => value.to_string(),
    }
}

/// `isEncryption` for a method string — see [`crate::block::is_encryption`].
pub use crate::block::is_encryption;

/// `canonizeCompressionMethod` for an encryption algorithm (read/legacy parser):
/// `"aes"` becomes `"aes-256/ctr:n210000:r0"`.
pub fn canonize(algorithm: &str) -> Option<String> {
    let mut parts = algorithm.split(':');
    let name = parts.next().unwrap_or("");
    let params: Vec<&str> = parts.collect();
    Encryption::parse(name, &params).map(|e| e.show())
}

/// Canonicalise and enforce the post-quantum write policy for `-ae` on NEW archives.
///
/// Deliberate divergence from FreeArc / DArc86:
/// * Bare `-ae aes` / `-ae aes-256` defaults to authenticated `aes-256/gcm` with
///   Argon2id (`:a65536:t3:l1:h1`), while explicit `/ctr` or `:n<iters>` are
///   honoured for 256-bit ciphers (enabling PQ-safe cross-decryption with older
///   readers when explicitly requested).
/// * Weak algorithms are **refused** for writing (legacy archives remain fully
///   readable):
///   - Blowfish (64-bit block cipher);
///   - Any key length below 256 bits (`aes-128`, `aes-192`, `serpent-128`, etc.),
///     because Grover's algorithm halves symmetric security;
///   - Legacy broken hex decoding (`:h0`), which reduces 256-bit keys to ~208 bits.
pub fn canonize_for_writing(algorithm: &str) -> Result<String, String> {
    let mut parts = algorithm.split(':');
    let raw_name = parts.next().unwrap_or("");
    let user_params: Vec<&str> = parts.collect();

    let has_explicit_mode = raw_name.contains('/');
    let has_explicit_kdf = user_params
        .iter()
        .any(|p| p.starts_with('n') || p.starts_with('a') || p.starts_with('t') || p.starts_with('l') || p.starts_with('q'));

    // Upgrade bare `aes` / `aes-256` (no `/mode` and no `:n`) to `aes/gcm`.
    let effective_name = if !has_explicit_mode && !has_explicit_kdf {
        let (cipher_part, _) = split_once_c(raw_name, '-');
        if Cipher::from_name(cipher_part) == Some(Cipher::Aes) {
            format!("{raw_name}/gcm")
        } else {
            raw_name.to_string()
        }
    } else {
        raw_name.to_string()
    };

    let mut params: Vec<&str> = Vec::with_capacity(user_params.len() + 4);
    params.push("h1");
    if !has_explicit_kdf {
        params.push("a65536");
        params.push("t3");
        params.push("l1");
    }
    params.extend(user_params);

    let e = Encryption::parse(&effective_name, &params)
        .ok_or_else(|| format!("invalid encryption algorithm {algorithm:?}"))?;

    if e.cipher == Cipher::Blowfish {
        return Err(
            "blowfish (64-bit block cipher) is refused for new archives; use aes-256/gcm, serpent-256, or twofish-256 (legacy archives remain readable)".into()
        );
    }
    if e.key_size < 32 {
        return Err(format!(
            "{}-{} is refused for new archives: post-quantum security requires >= 256-bit keys (legacy archives remain readable)",
            e.cipher.name(),
            e.key_size * 8
        ));
    }
    if !e.hex_fix {
        return Err(
            "legacy broken hex encoding (:h0) reduces effective key entropy below 256 bits and is refused for new archives (legacy archives remain readable)".into()
        );
    }
    if e.mode == Mode::Gcm && e.cipher != Cipher::Aes {
        return Err("GCM authenticated mode is only supported with AES-256".into());
    }
    match &e.kdf {
        Kdf::Pbkdf2 { iterations } => {
            if *iterations == 0 {
                return Err("PBKDF2 iteration count (:n) must be at least 1".into());
            }
        }
        Kdf::Argon2id { mem_kib, time, lanes } => {
            if *mem_kib < 64 || *time == 0 || *lanes == 0 {
                return Err(format!(
                    "invalid Argon2id parameters :a{mem_kib}:t{time}:l{lanes} (require a>=64, t>=1, l>=1)"
                ));
            }
        }
        Kdf::MlKem1024 { .. } => {}
    }

    Ok(e.show())
}

/// `generateEncryption` (`Encryption.hs:36`) — for each algorithm in the chain,
/// draw a fresh salt and IV, derive the key, and return the real and stored
/// forms.
pub fn generate(algorithms: &[String], password: &[u8]) -> Result<(Vec<String>, Vec<String>), Error> {
    generate_with_pubkey(algorithms, password, None)
}

/// Generate per-block encryption chains, optionally encapsulating a fresh
/// NIST FIPS 203 ML-KEM-1024 shared secret to `pubkey` (hybridised with
/// `password` via HKDF-SHA3-512 when `password` is non-empty).
pub fn generate_with_pubkey(
    algorithms: &[String],
    password: &[u8],
    pubkey: Option<&[u8]>,
) -> Result<(Vec<String>, Vec<String>), Error> {
    let mut real = Vec::with_capacity(algorithms.len());
    let mut stored = Vec::with_capacity(algorithms.len());
    for algorithm in algorithms {
        let mut parts = algorithm.split(':');
        let name = parts.next().unwrap_or("");
        let params: Vec<&str> = parts.collect();
        let mut e = match Encryption::parse(name, &params) {
            Some(e) => e,
            None => return Err(Error::BadMethod(algorithm.clone())),
        };
        let mut iv = vec![0u8; e.iv_size];
        let mut salt = vec![0u8; e.key_size];
        darc_crypto::random::fill_secure(&mut iv).map_err(|_| Error::NoEntropy)?;
        darc_crypto::random::fill_secure(&mut salt).map_err(|_| Error::NoEntropy)?;

        let (key, code) = if let Some(ek) = pubkey {
            let (ct, ss) = kem::mlkem1024_encapsulate(ek).map_err(|err| Error::Kem(err.to_string()))?;
            e.kdf = Kdf::MlKem1024 { ct_b64: kem::encode_ct_b64url(&ct) };
            e.num_iterations = 0;
            e.hex_fix = true;
            e.derive_kem_key(&ss, password, &salt, PQ_CHECK_CODE_SIZE)?
        } else {
            let check_len = e.write_check_code_size();
            e.derive_key(password, &salt, check_len)
        };

        e.key = encode16(&key);
        e.iv = encode16(&iv);
        e.salt = encode16(&salt);
        e.code = encode16(&code);
        real.push(e.show_real());
        stored.push(e.show_stored());
    }
    Ok((real, stored))
}

/// `generateDecryption` (`Encryption.hs:53`) — password/keyfile decryption.
pub fn generate_decryption(
    compressor: &[String],
    passwords: &[Vec<u8>],
    keyfiles: &[Vec<u8>],
) -> Result<Vec<String>, Error> {
    generate_decryption_with_seckeys(compressor, passwords, keyfiles, &[])
}

/// Walk a chain read from an archive and resolve every encryption link using
/// candidate passwords, keyfiles, and/or ML-KEM-1024 secret keys.
pub fn generate_decryption_with_seckeys(
    compressor: &[String],
    passwords: &[Vec<u8>],
    keyfiles: &[Vec<u8>],
    seckeys: &[Vec<u8>],
) -> Result<Vec<String>, Error> {
    let mut out = Vec::with_capacity(compressor.len());
    for method in compressor {
        if !is_encryption(method) {
            out.push(method.clone());
            continue;
        }
        let mut parts = method.split(':');
        let name = parts.next().unwrap_or("");
        let params: Vec<&str> = parts.collect();
        let mut e = match Encryption::parse(name, &params) {
            Some(e) => e,
            None => return Err(Error::BadMethod(method.clone())),
        };
        let salt = decode16(&e.salt)
            .ok_or_else(|| Error::BadHex { field: "salt", value: e.salt.clone() })?;
        let stored_code = decode16(&e.code)
            .ok_or_else(|| Error::BadHex { field: "check code", value: e.code.clone() })?;
        let key = match &e.kdf {
            Kdf::MlKem1024 { ct_b64 } => {
                find_kem_key(&e, ct_b64, &salt, &stored_code, passwords, keyfiles, seckeys)?
            }
            Kdf::Pbkdf2 { .. } | Kdf::Argon2id { .. } => {
                find_key(&e, &salt, &stored_code, passwords, keyfiles)?
            }
        };
        e.key = encode16(&key);
        out.push(format!("{}:k{}", method, e.key));
    }
    Ok(out)
}

/// `checkPwd` over every candidate using constant-time check-code comparison.
fn find_key(
    e: &Encryption,
    salt: &[u8],
    stored_code: &[u8],
    passwords: &[Vec<u8>],
    keyfiles: &[Vec<u8>],
) -> Result<Zeroizing<Vec<u8>>, Error> {
    for password in passwords {
        // keyfiles ++ [""] -- the empty keyfile is always tried last.
        for keyfile in keyfiles.iter().map(Vec::as_slice).chain(core::iter::once(&[][..])) {
            let mut candidate = Zeroizing::new(password.clone());
            candidate.extend_from_slice(keyfile);
            let (key, code) = e.derive_key(&candidate, salt, stored_code.len());
            if ct_eq(&code, stored_code) {
                return Ok(key);
            }
        }
    }
    Err(Error::BadPassword)
}

/// Decapsulate an ML-KEM-1024 ciphertext with candidate secret keys (and
/// optional hybrid passwords/keyfiles) and verify the check code in constant time.
fn find_kem_key(
    e: &Encryption,
    ct_b64: &str,
    salt: &[u8],
    stored_code: &[u8],
    passwords: &[Vec<u8>],
    keyfiles: &[Vec<u8>],
    seckeys: &[Vec<u8>],
) -> Result<Zeroizing<Vec<u8>>, Error> {
    if seckeys.is_empty() {
        return Err(Error::MissingSecretKey);
    }
    let ct = kem::decode_ct_b64url(ct_b64).map_err(|err| Error::Kem(err.to_string()))?;
    for sk_seed in seckeys {
        let ss = match kem::mlkem1024_decapsulate(sk_seed, &ct) {
            Ok(ss) => ss,
            Err(_) => continue,
        };
        // Try provided passwords first, then empty password (for pure-KEM
        // archives encrypted with --pubkey alone).
        for password in passwords.iter().map(Vec::as_slice).chain(core::iter::once(&[][..])) {
            for keyfile in keyfiles.iter().map(Vec::as_slice).chain(core::iter::once(&[][..])) {
                let mut candidate = Zeroizing::new(password.to_vec());
                candidate.extend_from_slice(keyfile);
                if let Ok((key, code)) = e.derive_kem_key(&ss, &candidate, salt, stored_code.len()) {
                    if ct_eq(&code, stored_code) {
                        return Ok(key);
                    }
                }
            }
        }
    }
    Err(Error::BadPassword)
}

/// The bytes a Haskell `String` password becomes on the way into the KDF.
pub fn password_bytes(password: &str) -> Vec<u8> {
    password.chars().map(|c| (u32::from(c) & 0xff) as u8).collect()
}

/// Read and decode an armored FIPS 203 ML-KEM-1024 public encapsulation key file.
pub fn load_mlkem_public_key(path: &std::path::Path) -> Result<Vec<u8>, String> {
    let text = std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    kem::decode_public_key_armor(&text).map_err(|e| format!("{}: {e}", path.display()))
}

/// Read and decode an armored FIPS 203 ML-KEM-1024 secret seed file.
pub fn load_mlkem_secret_key(path: &std::path::Path) -> Result<Vec<u8>, String> {
    let text = std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    kem::decode_secret_key_armor(&text)
        .map(|seed| seed.to_vec())
        .map_err(|e| format!("{}: {e}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The canonical form the command line produces. The shape was measured
    /// from an archive the reference build wrote with `-hpSECRET`; the
    /// iteration count is `ENCRYPTION_METHOD`'s constructor default, which has
    /// since moved from FreeArc's 1000 to OWASP's 210000 and must move on both
    /// sides together.
    #[test]
    fn the_default_algorithm_canonizes_the_way_the_reference_writes_it() {
        assert_eq!(canonize("aes").as_deref(), Some("aes-256/ctr:n210000:r0"));
    }

    #[test]
    fn every_cipher_canonizes_to_its_own_default_key_size() {
        assert_eq!(canonize("blowfish").as_deref(), Some("blowfish-448/ctr:n210000:r0"));
        assert_eq!(canonize("serpent").as_deref(), Some("serpent-256/ctr:n210000:r0"));
        assert_eq!(canonize("twofish").as_deref(), Some("twofish-256/ctr:n210000:r0"));
        assert_eq!(canonize("aes-128/cfb").as_deref(), Some("aes-128/cfb:n210000:r0"));
        // An explicit count still wins, which is what keeps every archive
        // written before the default moved readable.
        assert_eq!(canonize("aes:n5000").as_deref(), Some("aes-256/ctr:n5000:r0"));
        assert_eq!(canonize("aes:n1000").as_deref(), Some("aes-256/ctr:n1000:r0"));
    }

    /// `keySize/8` is integer division and happens *before* the zero test, so a
    /// key size under 8 bits reads as "use the default" rather than as a tiny
    /// key. Rounding up or rejecting would both diverge.
    #[test]
    fn a_key_size_below_one_byte_falls_back_to_the_default() {
        assert_eq!(canonize("aes-4").as_deref(), Some("aes-256/ctr:n210000:r0"));
        assert_eq!(canonize("aes-0").as_deref(), Some("aes-256/ctr:n210000:r0"));
        // 12 bits is one byte after truncation, and one byte it stays.
        assert_eq!(canonize("aes-12").as_deref(), Some("aes-8/ctr:n210000:r0"));
    }

    #[test]
    fn a_second_separator_is_not_split_off() {
        // split(..., 3) leaves "ctr/x" whole, and find_mode refuses it.
        assert_eq!(canonize("aes/ctr/x"), None);
        assert_eq!(canonize("aes/cbc"), None);
        assert_eq!(canonize("rijndael"), None);
    }

    #[test]
    fn an_unknown_or_empty_parameter_refuses_the_whole_string() {
        assert_eq!(canonize("aes:z5"), None);
        assert_eq!(canonize("aes:"), None);
        assert_eq!(canonize("aes:nx"), None);
    }

    /// The exact string an archive from the reference build carries, parsed
    /// back into its parts. Lifted from `-hpSECRET` output, not constructed.
    #[test]
    fn a_stored_method_from_the_reference_parses_into_its_parts() {
        let m = "aes-256/ctr:n1000:r0:s9b22fbc808790c607d44dcfe9d97995b8f152c1451a3840b6c7e0170eae6a59e:c0925:i5f389af10cae78aebbcc21f4541dc3f5";
        let mut parts = m.split(':');
        let name = parts.next().expect("has a name");
        let params: Vec<&str> = parts.collect();
        let e = Encryption::parse(name, &params).expect("parses");
        assert_eq!(e.cipher, Cipher::Aes);
        assert_eq!(e.mode, Mode::Ctr);
        assert_eq!(e.key_size, 32);
        assert_eq!(e.iv_size, 16);
        assert_eq!(e.num_iterations, 1000);
        assert_eq!(decode16(&e.salt).expect("salt is hex").len(), 32, "the salt is keySize bytes");
        assert_eq!(decode16(&e.code).expect("code is hex").len(), 2, "checkCodeSize is 2");
        assert_eq!(decode16(&e.iv).expect("iv is hex").len(), 16, "the IV is one block");
        assert!(e.key.is_empty(), "an archive never stores the key");
        // And it prints back to exactly the same string, in the s/c/i order
        // generateEncryption appends them in.
        assert_eq!(e.show_stored(), m);
    }

    /// The one mistake with real consequences: the stored chain must not carry
    /// the key. Asserted against the generator's output, not against a
    /// hand-written string.
    #[test]
    fn the_stored_chain_never_contains_the_key() {
        let (real, stored) =
            generate(&["aes-256/ctr:n1000:r0".to_string()], b"hunter2").expect("generates");
        let key_hex = real[0]
            .split(":k")
            .nth(1)
            .and_then(|s| s.split(':').next())
            .expect("the real chain has a key");
        assert_eq!(key_hex.len(), 64, "a 256-bit key");
        assert!(!stored[0].contains(":k"), "stored chain has a k parameter: {}", stored[0]);
        assert!(!stored[0].contains(key_hex), "stored chain leaks the key bytes");
        assert!(stored[0].contains(":s"), "stored chain has no salt: {}", stored[0]);
        assert!(stored[0].contains(":c"), "stored chain has no check code: {}", stored[0]);
    }

    /// Two blocks encrypted with the same password must not share a salt or an
    /// IV — reusing either across blocks would be the classic CTR failure.
    #[test]
    fn each_call_draws_a_fresh_salt_and_iv() {
        let alg = vec!["aes-256/ctr:n1000:r0".to_string()];
        let (real_a, stored_a) = generate(&alg, b"pw").expect("generates");
        let (real_b, stored_b) = generate(&alg, b"pw").expect("generates");
        assert_ne!(stored_a, stored_b, "salt and IV repeated across blocks");
        assert_ne!(real_a, real_b, "key and IV repeated across blocks");
    }

    /// The round trip the whole feature rests on: what `generate` stores must
    /// let `generate_decryption` rebuild the same key, and a wrong password
    /// must be rejected rather than producing a different key silently.
    #[test]
    fn the_stored_chain_recovers_the_key_only_with_the_right_password() {
        let alg = vec!["aes-256/ctr:n1000:r0".to_string()];
        let (real, stored) = generate(&alg, b"correct horse").expect("generates");
        let chain = vec!["lzma:1mb".to_string(), stored[0].clone()];

        let keyed = generate_decryption(&chain, &[b"correct horse".to_vec()], &[])
            .expect("the right password verifies");
        assert_eq!(keyed[0], "lzma:1mb", "a non-encryption link was rewritten");
        let recovered = keyed[1].split(":k").nth(1).expect("has a key");
        let original = real[0].split(":k").nth(1).and_then(|s| s.split(':').next());
        assert_eq!(Some(recovered), original);

        let err = generate_decryption(&chain, &[b"wrong".to_vec()], &[]).expect_err("refuses");
        assert_eq!(err, Error::BadPassword);
    }

    /// Keyfiles are appended to the password, and the empty keyfile is tried
    /// last — so a password that needs no keyfile still opens the block.
    #[test]
    fn a_keyfile_is_appended_to_the_password_and_the_empty_one_is_still_tried() {
        let alg = vec!["aes-256/ctr:n1000:r0".to_string()];
        let (_, with_file) = generate(&alg, b"pwKEYFILE").expect("generates");
        let (_, without) = generate(&alg, b"pw").expect("generates");

        generate_decryption(&with_file, &[b"pw".to_vec()], &[b"KEYFILE".to_vec()])
            .expect("password + keyfile verifies");
        generate_decryption(&without, &[b"pw".to_vec()], &[b"KEYFILE".to_vec()])
            .expect("the empty keyfile is tried too");
        let err = generate_decryption(&with_file, &[b"pw".to_vec()], &[])
            .expect_err("without the keyfile it cannot verify");
        assert_eq!(err, Error::BadPassword);
    }

    /// End to end through the cipher, with the real chain on both sides.
    ///
    /// `:n1000` throughout, and not because the default is wrong: this exercises
    /// the CIPHER plumbing, and every algorithm here would otherwise pay for two
    /// 210000-iteration derivations. Left at the default, this one test took 40
    /// seconds. The default itself is asserted in the canonize tests, which
    /// derive nothing.
    #[test]
    fn a_block_encrypted_with_the_real_chain_decrypts_with_the_recovered_one() {
        for algorithm in ["aes", "blowfish", "serpent", "twofish", "aes-128/cfb", "twofish/cfb"] {
            let alg = vec![canonize(&format!("{algorithm}:n1000")).expect("canonizes")];
            let (real, stored) = generate(&alg, b"s3cret").expect("generates");
            let plain: Vec<u8> = (0..40_000u32).map(|i| (i % 253) as u8).collect();

            let mut buf = plain.clone();
            method_of(&real[0]).apply(&mut buf, true).expect("encrypts");
            assert_ne!(buf, plain, "{algorithm} left the block in the clear");

            let keyed = generate_decryption(&stored, &[b"s3cret".to_vec()], &[])
                .expect("the password verifies");
            method_of(&keyed[0]).apply(&mut buf, false).expect("decrypts");
            assert_eq!(buf, plain, "{algorithm} did not round-trip");
        }
    }

    fn method_of(s: &str) -> Encryption {
        let mut parts = s.split(':');
        let name = parts.next().unwrap_or("");
        let params: Vec<&str> = parts.collect();
        Encryption::parse(name, &params).expect("parses")
    }

    /// A password character above U+00FF contributes its low byte, because the
    /// Haskell marshals with `fromIntegral . ord` into `Word8`. UTF-8 encoding
    /// it instead would send different bytes to the KDF.
    #[test]
    fn a_password_character_contributes_its_low_byte_not_its_utf8() {
        assert_eq!(password_bytes("abc"), b"abc");
        assert_eq!(password_bytes("é"), vec![0xe9]);
        assert_eq!(password_bytes("\u{101}"), vec![0x01]);
    }

    /// The broken decoder, pinned against a ciphertext an old build produced.
    ///
    /// The vector is a real archive: `arc a -m0 -pSECRET` over 64 `'A'`s,
    /// written before `:h1` existed, whose stored method named this salt and
    /// IV. Decoding its key as hex gives a key whose check code STILL MATCHES —
    /// which is why catching this needed a ciphertext and could not come from a
    /// round trip. Without this vector there is nothing keeping the legacy read
    /// path honest, since no current build writes archives it can be tested on.
    #[test]
    fn the_legacy_decoder_reproduces_an_old_builds_ciphertext() {
        assert_eq!(decode16_broken("0a"), vec![0x00], "'a' is 0, not 10");
        assert_eq!(decode16_broken("ff"), vec![0x55], "'f' is 5, not 15");
        assert_eq!(decode16_broken("09"), vec![0x09], "digits are unchanged");
        assert_eq!(decode16_broken("FF"), vec![0x55], "tolower first");
        // …and the correct decoder disagrees, so a test exercising one of them
        // cannot silently be exercising the other.
        assert_eq!(decode16("ff"), Some(vec![0xff]));

        // No ":h1" -- an archive from before the parameter existed.
        let e = method_of(
            "aes-256/ctr:n1000:r0\
             :kf012ca272b5efb2bbe496b21da1ee037004ff64d3a2ee911c842316cf886e145\
             :i6090b4cacecf5fb120ba94b9125db455",
        );
        assert!(!e.hex_fix, "an archive with no :h parameter is a legacy one");
        let mut buf = vec![b'A'; 64];
        e.apply(&mut buf, true).expect("encrypts");
        assert_eq!(
            encode16(&buf),
            "99743a501df4b37ccd871a8b9e55d30ee5490ef3ed946743e7ed5a375bce657d\
             2d05749e280c7b834d047942a79712fcc37867e056951ea35548159ccce3453c"
                .replace(char::is_whitespace, ""),
            "the legacy path no longer reproduces what an old build wrote"
        );

        // The same method WITH :h1 must produce different bytes -- otherwise
        // the parameter is being ignored and old archives are being read with
        // the new decoder, or the reverse.
        let fixed = method_of(
            "aes-256/ctr:n1000:r0:h1\
             :kf012ca272b5efb2bbe496b21da1ee037004ff64d3a2ee911c842316cf886e145\
             :i6090b4cacecf5fb120ba94b9125db455",
        );
        assert!(fixed.hex_fix);
        let mut fixed_buf = vec![b'A'; 64];
        fixed.apply(&mut fixed_buf, true).expect("encrypts");
        assert_ne!(fixed_buf, buf, ":h1 changed nothing, so it is being ignored");
    }

    /// The salt and the check code come off the Haskell side, which always used
    /// real hexadecimal. Decoding them with the broken function would derive a
    /// different key from the same archive — in EITHER format.
    #[test]
    fn the_salt_was_always_ordinary_hex() {
        let salt_hex = "12c17eb14283b3d7b60d28c204b304cc79a06a290c36186d49aaf58f901f1c08";
        assert_eq!(decode16(salt_hex).expect("hex")[0], 0x12);
        assert_eq!(decode16(salt_hex).expect("hex")[1], 0xc1);
        assert_ne!(decode16_broken(salt_hex)[1], 0xc1, "the two decoders must differ here");
    }

    /// PQ write policy: bare `aes` upgrades to AES-256-GCM + Argon2id + `:h1`;
    /// explicit 256-bit CTR/PBKDF2 is allowed; weak ciphers, <256-bit keys,
    /// and `:h0` are refused for writing while `canonize` keeps reading them.
    #[test]
    fn pq_write_policy_enforces_256bit_and_refuses_weak_algorithms() {
        assert_eq!(
            canonize_for_writing("aes").as_deref(),
            Ok("aes-256/gcm:a65536:t3:l1:r0:h1")
        );
        assert_eq!(
            canonize_for_writing("aes-256/gcm").as_deref(),
            Ok("aes-256/gcm:a65536:t3:l1:r0:h1")
        );
        assert_eq!(
            canonize_for_writing("aes/ctr:n210000").as_deref(),
            Ok("aes-256/ctr:n210000:r0:h1")
        );
        assert_eq!(
            canonize_for_writing("serpent").as_deref(),
            Ok("serpent-256/ctr:a65536:t3:l1:r0:h1")
        );
        assert_eq!(
            canonize_for_writing("twofish/ctr:n5000").as_deref(),
            Ok("twofish-256/ctr:n5000:r0:h1")
        );
        // Weak algorithms MUST be refused for new archives.
        assert!(canonize_for_writing("aes:h0").is_err(), ":h0 must be refused");
        assert!(canonize_for_writing("aes-128").is_err(), "128-bit key must be refused");
        assert!(canonize_for_writing("aes-192").is_err(), "192-bit key must be refused");
        assert!(canonize_for_writing("aes-128/gcm").is_err(), "128-bit GCM must be refused");
        assert!(canonize_for_writing("blowfish").is_err(), "blowfish must be refused");
        assert!(canonize_for_writing("blowfish/cfb:n5000").is_err(), "blowfish must be refused");
        assert!(canonize_for_writing("serpent-128").is_err(), "128-bit serpent must be refused");
        assert!(canonize_for_writing("twofish-192").is_err(), "192-bit twofish must be refused");
        assert!(canonize_for_writing("serpent/gcm").is_err(), "non-AES GCM must be refused");
        // Reading is unaffected: canonize still parses every legacy string.
        assert_eq!(canonize("aes").as_deref(), Some("aes-256/ctr:n210000:r0"));
        assert_eq!(canonize("blowfish/cfb:n5000").as_deref(), Some("blowfish-448/cfb:n5000:r0"));
    }

    /// The generator must carry `:h1` into the archive, or every archive it
    /// writes claims the legacy decoding while using the new one.
    #[test]
    fn a_generated_chain_records_which_decoding_it_used() {
        let alg = vec![canonize_for_writing("aes:n1000").expect("canonizes")];
        let (real, stored) = generate(&alg, b"pw").expect("generates");
        assert!(stored[0].contains(":h1"), "the archive does not record :h1: {}", stored[0]);
        assert!(real[0].contains(":h1"));
        assert!(method_of(&stored[0]).hex_fix);
    }

    #[test]
    fn argon2id_aes256_gcm_round_trip_and_tamper_detection() {
        // Use small Argon2id memory in unit test for speed; default is tested in canonize.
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

        let keyed = generate_decryption(&stored, &[b"quantum-pass".to_vec()], &[])
            .expect("recovers key");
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
        let keyed = generate_decryption_with_seckeys(&stored, &[], &[], &[dk.to_vec()])
            .expect("decapsulates");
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

    #[test]
    fn hex_round_trips_and_a_trailing_odd_digit_is_dropped() {
        assert_eq!(encode16(&[0x00, 0x0f, 0xa5, 0xff]), "000fa5ff");
        assert_eq!(decode16("000fa5ff"), Some(vec![0x00, 0x0f, 0xa5, 0xff]));
        assert_eq!(decode16("abc"), None, "an odd digit count is damage, not a short field");
        assert_eq!(decode16("zz"), None, "a non-hex digit is damage");
    }

    /// `strncopy` truncates at the field width instead of refusing, so a method
    /// string with an over-long key is still readable.
    #[test]
    fn an_over_long_hex_field_is_truncated_not_rejected() {
        let long = "a".repeat(200);
        let e = method_of(&format!("aes:k{long}"));
        assert_eq!(e.key.len(), MAX_HEX_LEN);
    }
}
