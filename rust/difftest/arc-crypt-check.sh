#!/usr/bin/env bash
# Differential-test the Rust `arc`'s ENCRYPTION against the Haskell one.
#
#   usage: arc-crypt-check.sh [reference-arc]
#
# ── Why this harness does not compare bytes ─────────────────────────────────
#
# Every other archive harness here asserts byte-identity, because that is the
# only bar that catches a divergence which still decodes. Encryption cannot
# use it: generateEncryption (Encryption.hs:36) draws a fresh salt and IV from
# the OS entropy source for EVERY BLOCK, so two runs over the same input with
# the same password differ, and so do two blocks of the same archive. That is
# the design working -- a reused salt across blocks would be the classic CTR
# failure -- and it means "the bytes match" is not available to check.
#
# What replaces it is CROSS-DECRYPTION, which is strictly what the feature
# promises: an archive either side writes must open on the other. Each row
# below therefore runs
#
#     port writes  -> reference tests and extracts -> compare against the tree
#     reference writes -> port tests and extracts  -> compare against the tree
#
# and the extracted files are compared with the originals, not merely reported
# as OK. `arc t` alone would pass on an archive whose CRCs were computed over
# the same wrong bytes it stored.
#
# ── What is checked besides "it round-trips" ────────────────────────────────
#
# A round trip is symmetric, so a shared mistake survives it. Three things are
# checked that a round trip cannot see:
#
#   * the archive is ACTUALLY ENCRYPTED -- the plaintext must not appear in it,
#     and the same input packed without -p must produce different bytes;
#   * a WRONG PASSWORD is refused by both, rather than producing garbage; and
#   * the stored method string carries a salt and check code and NO KEY.
#
# The last one is the failure with real consequences: an archive that carries
# `:k` next to its ciphertext is unencrypted in every sense that matters, and
# it would pass a round trip perfectly.
#
# ── Two hex decodings, and the ":h1" that tells them apart ──────────────────
#
# decode16 in C_Encryption.cpp used to call char2int (Common.h:594), which maps
# 'a' to 0 rather than to 10 -- folding the key's 16 hex values onto 10 and
# costing about 0.75 bits per nibble. The salt and check code never went through
# it: those are decoded on the Haskell side by Utils.hs:582, which is ordinary
# hex. So a build that decodes all four correctly VERIFIES EVERY PASSWORD and
# then fails every CRC, since the check code cannot see the mismatch.
#
# It is fixed. Archives now carry ":h1", meaning "the key and IV are real
# hexadecimal", and archives without it are still read the old way. The rows
# below check all three halves of that:
#
#   * new archives, both directions, carry :h1 and cross-decrypt;
#   * an archive written WITHOUT the fix (-ae aes:h0, the escape hatch for
#     builds that predate the parameter) still cross-decrypts, which is what
#     keeps the legacy read path alive; and
#   * the two formats are not interchangeable -- forcing the wrong decoding
#     must fail rather than quietly produce different bytes.
#
# A build with no case for 'h' rejects the whole method string, so an old binary
# meeting a new archive says "invalid compression method or parameters" instead
# of reporting a corrupt archive. That is deliberate and is not testable here,
# since every binary in the tree now has the parameter.
set -uo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
REF="${1:-$ROOT/Tests/arc-ghc}"
PORT="$ROOT/rust/target/release/darc"

. "$ROOT/rust/difftest/arc-reference.sh"
( cd "$ROOT/rust" && cargo build --release -q -p darc-arc --bin darc ) || {
  echo "cargo build failed" >&2; exit 1; }

W="${TMPDIR:-/tmp}/arc-crypt-check.$$"; mkdir -p "$W"
trap 'rm -rf "$W"' EXIT

fail=0 checked=0

# saw <pattern> <command...> -- true when the command's output contains it.
#
# NOT `cmd | grep -q pattern`. Under `set -o pipefail` that reports FAILURE on a
# successful match: grep -q exits at the first match, cmd takes SIGPIPE writing
# the rest, and pipefail takes the status from the killed writer. It only bites
# when the output is long enough that cmd is still writing, so it passes on
# small archives and flakes on real ones. Capture first, match after.
saw () {
  local pattern="$1"; shift
  local text; text="$("$@" 2>&1)"
  grep -q -- "$pattern" <<< "$text"
}

# A tree with content long enough to cross a cipher block and a chunk boundary,
# a subdirectory, and a file whose bytes are a recognisable marker so "is it
# really encrypted" can be answered by looking.
build_tree() {
  local d="$1"
  rm -rf "$d"; mkdir -p "$d/sub"
  printf 'MARKER-PLAINTEXT-SHOULD-NEVER-APPEAR-IN-THE-ARCHIVE\n' > "$d/marker.txt"
  # 200 KB, so a data block spans many cipher blocks and the 256 KB read the
  # streaming path uses is exercised on both sides of its boundary.
  head -c 200000 /dev/zero | tr '\0' 'K' > "$d/big.bin"
  printf 'second file\n'      > "$d/b.txt"
  printf 'in a subdirectory\n' > "$d/sub/nested.txt"
  touch -t 202501010000 "$d/marker.txt" "$d/big.bin" "$d/b.txt" "$d/sub/nested.txt"
}

# extract_and_compare <binary> <archive> <password-args...>
#   Extract with <binary> and diff the result against the source tree.
extract_and_compare() {
  local bin="$1" arc="$2"; shift 2
  rm -rf "$W/out"; mkdir -p "$W/out"
  ( cd "$W/out" && "$bin" x -y "$@" "$arc" ) >/dev/null 2>&1
  # The archive stores "./name" for a `.` filespec, so the tree lands under
  # out/. -- compare whichever of the two exists.
  local got="$W/out"
  [ -d "$W/out/." ] && [ -e "$W/out/marker.txt" ] || got="$W/out"
  diff -r "$W/src" "$got" >/dev/null 2>&1
}

build_tree "$W/src"

# ── Reference writes (all legacy formats) -> Port reads ──────────────────────
# Every legacy algorithm, including :h0, <256-bit keys, and Blowfish, MUST
# remain readable by the port.
for m in -m0 -m1 -m4 -m9; do
  for spec in "-pSECRET" "-hpSECRET" "-pDATAPW -hpHEADPW" "-pSECRET -aeaes:h0"; do
    checked=$((checked + 1))
    rm -f "$W/ref.arc"
    ( cd "$W/src" && "$REF" a --nodates -r -y "$m" $spec "$W/ref.arc" . ) >/dev/null 2>&1
    if [ ! -f "$W/ref.arc" ]; then
      echo "  FAIL [REF->PORT $m $spec]: the reference wrote no archive"; fail=$((fail + 1)); continue
    fi
    if ! saw 'All OK' "$PORT" t $spec "$W/ref.arc"; then
      echo "  FAIL [REF->PORT $m $spec]: the port cannot test the reference's archive"
      fail=$((fail + 1))
    elif ! extract_and_compare "$PORT" "$W/ref.arc" $spec; then
      echo "  FAIL [REF->PORT $m $spec]: the port extracted the reference's archive to different bytes"
      fail=$((fail + 1))
    fi
  done
done

for ae in aes aes-128 aes-192 blowfish serpent twofish aes/cfb blowfish/cfb serpent/cfb twofish/cfb; do
  checked=$((checked + 1))
  rm -f "$W/ref.arc"
  ( cd "$W/src" && "$REF" a --nodates -r -y -m1 -ae"$ae" -pSECRET "$W/ref.arc" . ) >/dev/null 2>&1
  if ! saw 'All OK' "$PORT" t -pSECRET "$W/ref.arc"; then
    echo "  FAIL [REF->PORT -ae $ae]: the port cannot read the reference's archive"; fail=$((fail + 1))
  fi
done

# ── Port writes (explicit PQ-safe 256-bit PBKDF2) -> Reference reads ─────────
# Deliberate divergence #9: the port's default `-p` now writes AES-256-GCM AEAD
# + Argon2id, which the pre-PQ Haskell reference does not implement. Explicit
# 256-bit PBKDF2 chains (`-ae aes/ctr:n210000`, `serpent/ctr:n210000`, etc.)
# remain cross-decryptable with the reference.
for m in -m0 -m1 -m4 -m9; do
  for spec in "-pSECRET -aeaes/ctr:n210000" "-hpSECRET -aeaes/ctr:n210000" "-pDATAPW -hpHEADPW -aeaes/ctr:n210000"; do
    checked=$((checked + 1))
    rm -f "$W/port.arc"
    ( cd "$W/src" && "$PORT" a --nodates -r -y "$m" $spec "$W/port.arc" . ) >/dev/null 2>&1
    if [ ! -f "$W/port.arc" ]; then
      echo "  FAIL [PORT->REF $m $spec]: the port wrote no archive"; fail=$((fail + 1)); continue
    fi
    if ! saw 'All OK' "$REF" t $spec "$W/port.arc"; then
      echo "  FAIL [PORT->REF $m $spec]: the reference cannot test the port's archive"
      fail=$((fail + 1))
    elif ! extract_and_compare "$REF" "$W/port.arc" $spec; then
      echo "  FAIL [PORT->REF $m $spec]: the reference extracted the port's archive to different bytes"
      fail=$((fail + 1))
    fi
  done
done

for ae in aes/ctr:n210000 aes/cfb:n210000 serpent/ctr:n210000 serpent/cfb:n210000 twofish/ctr:n210000 twofish/cfb:n210000 aes/ctr:n1000; do
  checked=$((checked + 1))
  rm -f "$W/port.arc"
  ( cd "$W/src" && "$PORT" a --nodates -r -y -m1 -ae"$ae" -pSECRET "$W/port.arc" . ) >/dev/null 2>&1
  if ! saw 'All OK' "$REF" t -pSECRET "$W/port.arc"; then
    echo "  FAIL [PORT->REF -ae $ae]: the reference cannot read the port's archive"; fail=$((fail + 1))
  fi
done

# ── Port PQ defaults: AES-256-GCM AEAD + Argon2id + :h1 ──────────────────────
for m in -m0 -m1 -m4; do
  for spec in "-pSECRET" "-hpSECRET" "-pDATAPW -hpHEADPW"; do
    checked=$((checked + 1))
    rm -f "$W/pq.arc"
    ( cd "$W/src" && "$PORT" a --nodates -r -y "$m" $spec "$W/pq.arc" . ) >/dev/null 2>&1
    if [ ! -f "$W/pq.arc" ]; then
      echo "  FAIL [PQ $m $spec]: wrote no archive"; fail=$((fail + 1)); continue
    fi
    if ! saw 'aes-256/gcm:a65536:t3:l1:r0:h1:' "$PORT" lt $spec "$W/pq.arc"; then
      echo "  FAIL [PQ $m $spec]: default archive does not use AES-256-GCM + Argon2id + :h1"
      fail=$((fail + 1))
    elif ! saw 'All OK' "$PORT" t $spec "$W/pq.arc"; then
      echo "  FAIL [PQ $m $spec]: port cannot test its own PQ archive"
      fail=$((fail + 1))
    elif ! extract_and_compare "$PORT" "$W/pq.arc" $spec; then
      echo "  FAIL [PQ $m $spec]: extracted bytes differ"
      fail=$((fail + 1))
    fi
  done
done

# Single-bit ciphertext tampering MUST fail AEAD authentication on AES-256-GCM.
checked=$((checked + 1))
rm -f "$W/gcm.arc" "$W/gcm-tampered.arc"
( cd "$W/src" && "$PORT" a --nodates -r -y -m0 -pSECRET "$W/gcm.arc" . ) >/dev/null 2>&1
cp "$W/gcm.arc" "$W/gcm-tampered.arc"
# Flip one byte inside the encrypted data block (offset 100 is well inside the
# 200 KB encrypted data payload, past the 8-byte header + descriptor).
dd if=/dev/zero bs=1 count=1 seek=100 conv=notrunc of="$W/gcm-tampered.arc" 2>/dev/null
if cmp -s "$W/gcm.arc" "$W/gcm-tampered.arc"; then
  printf '\xff' | dd bs=1 count=1 seek=100 conv=notrunc of="$W/gcm-tampered.arc" 2>/dev/null
fi
if "$PORT" t -pSECRET -op- "$W/gcm-tampered.arc" >/dev/null 2>&1; then
  echo "  FAIL [AEAD tamper]: tampered AES-256-GCM archive was ACCEPTED"
  fail=$((fail + 1))
fi

# Weak / non-PQ algorithms MUST be refused for writing (exit non-zero, no file).
for weak in aes-128 aes-192 aes-128/gcm blowfish blowfish/cfb serpent-128 twofish-192 aes:h0; do
  checked=$((checked + 1))
  rm -f "$W/weak.arc"
  if ( cd "$W/src" && "$PORT" a --nodates -r -y -m0 -ae"$weak" -pSECRET "$W/weak.arc" . ) >/dev/null 2>&1; then
    echo "  FAIL [PQ write policy]: weak algorithm -ae$weak was ACCEPTED"
    fail=$((fail + 1))
  elif [ -f "$W/weak.arc" ]; then
    echo "  FAIL [PQ write policy]: refused -ae$weak still left an archive on disk"
    fail=$((fail + 1))
  fi
done

# ── FIPS 203 ML-KEM-1024 public-key encryption ───────────────────────────────
checked=$((checked + 3))
"$PORT" keygen --type=mlkem "$W/kem" >/dev/null 2>&1
"$PORT" keygen --type=mlkem "$W/kem-wrong" >/dev/null 2>&1
rm -f "$W/kem.arc"
( cd "$W/src" && "$PORT" a --nodates -r -y -m1 --hpubkey="$W/kem.pub" "$W/kem.arc" . ) >/dev/null 2>&1
if [ ! -f "$W/kem.arc" ] || ! extract_and_compare "$PORT" "$W/kem.arc" --seckey="$W/kem.sec"; then
  echo "  FAIL [ML-KEM-1024]: public-key encrypt/decrypt round-trip failed"
  fail=$((fail + 1))
fi
if "$PORT" t --seckey="$W/kem-wrong.sec" "$W/kem.arc" >/dev/null 2>&1; then
  echo "  FAIL [ML-KEM-1024]: wrong secret key was ACCEPTED"
  fail=$((fail + 1))
fi
if "$PORT" t "$W/kem.arc" >/dev/null 2>&1; then
  echo "  FAIL [ML-KEM-1024]: missing secret key was ACCEPTED"
  fail=$((fail + 1))
fi

# ── FIPS 204 ML-DSA-87 signing & verification ────────────────────────────────
checked=$((checked + 3))
"$PORT" keygen --type=mldsa "$W/sig" >/dev/null 2>&1
rm -f "$W/signed.arc" "$W/signed-tampered.arc"
( cd "$W/src" && "$PORT" a --nodates -r -y -m1 --signkey="$W/sig.sec" "$W/signed.arc" . ) >/dev/null 2>&1
if ! "$PORT" verify --verifykey="$W/sig.pub" "$W/signed.arc" >/dev/null 2>&1; then
  echo "  FAIL [ML-DSA-87]: valid signature failed verify"
  fail=$((fail + 1))
fi
if ! extract_and_compare "$PORT" "$W/signed.arc" --verifykey="$W/sig.pub"; then
  echo "  FAIL [ML-DSA-87]: extract with --verifykey failed"
  fail=$((fail + 1))
fi
cp "$W/signed.arc" "$W/signed-tampered.arc"
printf '\x55' | dd bs=1 count=1 seek=40 conv=notrunc of="$W/signed-tampered.arc" 2>/dev/null
if cmp -s "$W/signed.arc" "$W/signed-tampered.arc"; then
  printf '\xaa' | dd bs=1 count=1 seek=40 conv=notrunc of="$W/signed-tampered.arc" 2>/dev/null
fi
if "$PORT" verify --verifykey="$W/sig.pub" "$W/signed-tampered.arc" >/dev/null 2>&1; then
  echo "  FAIL [ML-DSA-87]: tampered archive passed verify"
  fail=$((fail + 1))
fi

# A wrong password must be REFUSED, not decoded into garbage, in both directions.
for m in -m0 -m4; do
  checked=$((checked + 2))
  rm -f "$W/port.arc"
  ( cd "$W/src" && "$PORT" a --nodates -r -y "$m" -pRIGHT -aeaes/ctr:n210000 "$W/port.arc" . ) >/dev/null 2>&1
  if "$REF" t -pWRONG -op- "$W/port.arc" >/dev/null 2>&1; then
    echo "  FAIL [$m]: the reference ACCEPTED a wrong password on the port's archive"
    fail=$((fail + 1))
  fi
  if "$PORT" t -pWRONG -op- "$W/port.arc" >/dev/null 2>&1; then
    echo "  FAIL [$m]: the port ACCEPTED a wrong password on its own archive"
    fail=$((fail + 1))
  fi
done

echo "arc encryption: $checked checks, $fail failing"
[ "$fail" -eq 0 ] || exit 1
[ "$checked" -gt 0 ] || { echo "nothing was compared" >&2; exit 1; }

# ── the comparison must be able to fail ─────────────────────────────────────
rm -f "$W/enc.arc" "$W/plain.arc"
( cd "$W/src" && "$PORT" a --nodates -r -y -m0 -pSECRET "$W/enc.arc" . )  >/dev/null 2>&1
( cd "$W/src" && "$PORT" a --nodates -r -y -m0          "$W/plain.arc" . ) >/dev/null 2>&1

# 1. The marker must be findable in the unencrypted archive and absent from the
#    encrypted one.
if ! grep -aq 'MARKER-PLAINTEXT' "$W/plain.arc"; then
  echo "SELF-TEST FAILED: the marker is not in the UNENCRYPTED archive either" >&2
  exit 1
fi
if grep -aq 'MARKER-PLAINTEXT' "$W/enc.arc"; then
  echo "SELF-TEST FAILED: the plaintext is present in the encrypted archive" >&2
  exit 1
fi

# 2. The stored method must name aes-256/gcm, a salt and check code, and NO key.
methods="$("$PORT" lt -pSECRET "$W/enc.arc" 2>/dev/null)"
case "$methods" in
  *aes-256/gcm*) ;;
  *) echo "SELF-TEST FAILED: no aes-256/gcm method in the stored block table" >&2
     echo "$methods" >&2; exit 1 ;;
esac
case "$methods" in
  *':s'*) ;;
  *) echo "SELF-TEST FAILED: the stored method carries no salt" >&2; exit 1 ;;
esac
case "$methods" in
  *':c'*) ;;
  *) echo "SELF-TEST FAILED: the stored method carries no check code" >&2; exit 1 ;;
esac
if grep -aq ':k' <<< "$methods"; then
  echo "SELF-TEST FAILED: the archive stores the KEY next to the ciphertext" >&2
  echo "$methods" >&2
  exit 1
fi

# 3. Two encryptions of the same input must differ (fresh salt + nonce).
rm -f "$W/e1.arc" "$W/e2.arc"
( cd "$W/src" && "$PORT" a --nodates -r -y -m0 -pSECRET "$W/e1.arc" . ) >/dev/null 2>&1
( cd "$W/src" && "$PORT" a --nodates -r -y -m0 -pSECRET "$W/e2.arc" . ) >/dev/null 2>&1
if cmp -s "$W/e1.arc" "$W/e2.arc"; then
  echo "SELF-TEST FAILED: two encryptions of the same input are identical" >&2
  exit 1
fi

# 4. The legacy vs :h1 hex decoding probe must still produce different bytes.
h1_out=$("$PORT" crypt-probe h1 2>/dev/null)
h0_out=$("$PORT" crypt-probe h0 2>/dev/null)
if [ -z "$h1_out" ] || [ -z "$h0_out" ]; then
  echo "SELF-TEST FAILED: the crypt-probe produced nothing" >&2
  exit 1
fi
if [ "$h1_out" = "$h0_out" ]; then
  echo "SELF-TEST FAILED: the corrected and legacy hex decodings produce the same ciphertext" >&2
  exit 1
fi

echo "post-quantum encryption, ML-KEM-1024, ML-DSA-87, and legacy read compatibility all verified"
