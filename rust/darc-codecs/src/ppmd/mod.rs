//! PPMd var.H, ported from `Compression/PPMD/`.
//!
//! Unlike the other codecs here, this one admits no algorithmic latitude: the
//! model branches on its own allocator's state, so the suballocator's layout is
//! part of the compressed format. See [`suballoc`] for the measurement that
//! establishes this.

pub mod coder;
pub mod model;
pub mod stream;
pub mod suballoc;

use crate::ffi::{Io, FREEARC_ERRCODE_INVALID_COMPRESSOR, FREEARC_ERRCODE_NOT_ENOUGH_MEMORY, OK};
use core::ffi::c_int;
use model::Model;
use stream::PrimeStream;

/// Minimum PPMd suballocator size accepted for encoding (1 MiB, Shkarin's
/// PPMd var.H minimum). Smaller budgets either cannot hold the initial 256-state
/// root context (~1.8 KiB) or thrash the model.
pub const MIN_MEM: u32 = 1024 * 1024;
/// Maximum PPMd suballocator size (2047 MiB, matching `-m9`'s `ppmd:25:2047m`
/// and keeping 32-bit `SubAllocator` offsets / `GetUsedMemory` arithmetic
/// safely within signed 32-bit bounds).
pub const MAX_MEM: u32 = 2047 * 1024 * 1024;
/// Hard floor for decoding so a crafted archive can never panic inside
/// `start_model_rare` (which requires 129 units = 1548 bytes in the 7/8 units
/// area plus a non-empty 1/8 text area), while still decoding any valid legacy
/// archive down to 4 KiB.
const DECODE_MIN_MEM: u32 = 4 * 1024;

/// `ppmd_compress` (`C_PPMD.cpp:37`).
///
/// The C builds TWO `PRIME_STREAM`s over the same callback -- one that issues
/// "read" requests and one that issues "write" -- and that pairing is kept
/// here, since each carries its own 64 KB buffer.
///
/// Deliberate divergence from the C reference: budgets outside
/// `MIN_MEM..=MAX_MEM` are rejected cleanly with
/// `FREEARC_ERRCODE_INVALID_COMPRESSOR` rather than corrupting the heap or
/// panicking in `start_model_rare`.
pub fn compress(io: &Io, order: i32, mem: u32, mr_method: i32) -> c_int {
    if !(MIN_MEM..=MAX_MEM).contains(&mem) {
        return FREEARC_ERRCODE_INVALID_COMPRESSOR;
    }
    let mut m = Model::new();
    if !m.sa.start(mem as usize) {
        return FREEARC_ERRCODE_NOT_ENOUGH_MEMORY as c_int;
    }
    let mut fp_in = PrimeStream::new_reader(io);
    let mut fp_out = PrimeStream::new_writer(io);
    m.encode_file(&mut fp_out, &mut fp_in, order, mr_method);
    fp_out.flush();
    let mut err = OK;
    if fp_in.error() < 0 { err = fp_in.error(); }
    if fp_out.error() < 0 { err = fp_out.error(); }
    m.sa.stop();
    err
}

/// `ppmd_decompress` (`C_PPMD.cpp:75`).
pub fn decompress(io: &Io, order: i32, mem: u32, mr_method: i32) -> c_int {
    if !(DECODE_MIN_MEM..=MAX_MEM).contains(&mem) {
        return FREEARC_ERRCODE_INVALID_COMPRESSOR;
    }
    let mut m = Model::new();
    if !m.sa.start(mem as usize) {
        return FREEARC_ERRCODE_NOT_ENOUGH_MEMORY as c_int;
    }
    let mut fp_in = PrimeStream::new_reader(io);
    let mut fp_out = PrimeStream::new_writer(io);
    m.decode_file(&mut fp_out, &mut fp_in, order, mr_method);
    fp_out.flush();
    let mut err = OK;
    if fp_in.error() < 0 { err = fp_in.error(); }
    if fp_out.error() < 0 { err = fp_out.error(); }
    m.sa.stop();
    err
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::ffi::{c_char, c_void};

    unsafe extern "C" fn noop_cb(
        _what: *const c_char,
        _buf: *mut c_void,
        _size: c_int,
        _aux: *mut c_void,
    ) -> c_int {
        0
    }

    #[test]
    fn compress_and_decompress_reject_out_of_range_memory_without_panicking() {
        let io = unsafe { Io::new(Some(noop_cb), core::ptr::null_mut()) }.expect("io");
        for bad in [0, 512, MIN_MEM - 1, MAX_MEM + 1, u32::MAX] {
            assert_eq!(compress(&io, 8, bad, 0), FREEARC_ERRCODE_INVALID_COMPRESSOR);
        }
        for bad in [0, 512, DECODE_MIN_MEM - 1, MAX_MEM + 1, u32::MAX] {
            assert_eq!(decompress(&io, 8, bad, 0), FREEARC_ERRCODE_INVALID_COMPRESSOR);
        }
    }
}
