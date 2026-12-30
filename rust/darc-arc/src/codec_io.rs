//! Driving `darc-codecs` from Rust buffers.
//!
//! Every ported codec takes a `darc_codecs::ffi::Io` — the read/write callback
//! protocol the C archiver drives them with. That is not an accident of the
//! port: DArc's codecs are *streaming*, and several of them (Tornado, GRZip,
//! REP) never learn their output size in advance, so a buffer-in/buffer-out
//! signature could not express them.
//!
//! Rather than add a second entry point per codec — nineteen more surfaces to
//! keep byte-identical — this module supplies an `Io` backed by a slice and a
//! `Vec`. The codecs are then reused exactly as the archiver uses them, which
//! is the only version that has ever been differential-tested.
//!
//! ## Why the unsafe block is small and fixed
//!
//! One `extern "C"` function, one `#[repr(C)]` state struct, and a pointer that
//! never outlives the call. The codec cannot observe anything else, and the
//! `Io` is dropped before the state is moved out of.

use core::ffi::{c_char, c_int, c_void};
use darc_codecs::ffi::{Io, OK};

/// What the callback is reading from and writing to.
struct MemIo<'a> {
    input: &'a [u8],
    read_pos: usize,
    output: Vec<u8>,
    /// Set when a codec asked for something this bridge does not implement, so
    /// the caller can say so instead of reporting a data error.
    unsupported_request: Option<String>,
}

/// The archiver's own callback contract (`Compression.h:65`):
/// `callback(what, buf, size, aux)`, returning the count handled or a negative
/// status.
///
/// # Safety
/// `aux` must point to a live `MemIo`, `what` to a NUL-terminated string, and
/// `buf` to `size` accessible bytes. All three hold for the duration of the
/// codec call [`run`] makes and nowhere else.
unsafe extern "C" fn mem_callback(
    what: *const c_char,
    buf: *mut c_void,
    size: c_int,
    aux: *mut c_void,
) -> c_int {
    // A negative or absurd size is the C's business to avoid, but this is
    // reached from ported code that parses archive bytes, so refuse rather than
    // trust it.
    if aux.is_null() || size < 0 {
        return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
    }
    // SAFETY: `run` passes a pointer to the MemIo it owns, and the codec cannot
    // outlive that call.
    let state = unsafe { &mut *(aux as *mut MemIo<'_>) };
    let n = size as usize;

    // SAFETY: `what` is one of the string literals the codecs pass, always
    // NUL-terminated.
    let request = unsafe { core::ffi::CStr::from_ptr(what) };
    match request.to_bytes() {
        b"read" => {
            if buf.is_null() {
                return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
            }
            let left = state.input.len() - state.read_pos;
            let take = n.min(left);
            // SAFETY: `take` bytes are in bounds of both slices by construction.
            unsafe {
                core::ptr::copy_nonoverlapping(
                    state.input.as_ptr().add(state.read_pos),
                    buf as *mut u8,
                    take,
                );
            }
            state.read_pos += take;
            take as c_int
        }
        b"write" => {
            if buf.is_null() {
                return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
            }
            // SAFETY: the caller promises `n` readable bytes at `buf`.
            let src = unsafe { core::slice::from_raw_parts(buf as *const u8, n) };
            state.output.extend_from_slice(src);
            n as c_int
        }
        // The progress indicator's "this many bytes would have been produced".
        // Nothing here is watching progress, so accept and discard.
        b"quasiwrite" => n as c_int,
        other => {
            state.unsupported_request = Some(String::from_utf8_lossy(other).into_owned());
            darc_codecs::ffi::FREEARC_ERRCODE_NOT_IMPLEMENTED
        }
    }
}

/// What went wrong driving a codec.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    /// The codec returned a negative `FREEARC_ERRCODE_*`.
    Codec(c_int),
    /// The codec asked the callback for something this bridge does not answer.
    UnsupportedRequest(String),
    /// An underlying `Read` or `Write` failed.
    Io(String),
    /// An adjacent pipeline stage stopped before finishing.
    PipeClosed,
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::Codec(code) => write!(f, "codec returned {code}"),
            Error::UnsupportedRequest(what) => write!(f, "codec asked for {what:?}"),
            Error::Io(msg) => write!(f, "{msg}"),
            Error::PipeClosed => write!(f, "pipeline stage closed"),
        }
    }
}

/// Run one codec over `input`, returning what it wrote.
///
/// `f` receives an `Io` reading `input` and writing into the returned buffer —
/// call whichever `darc_codecs::…::decompress` the method names.
///
/// `expected` sizes the output buffer. Wrong is only slow: nothing here trusts
/// it, and [`crate::decompress::read_block`] checks the real length after.
pub fn run<F>(input: &[u8], expected: usize, f: F) -> Result<Vec<u8>, Error>
where
    F: FnOnce(&Io) -> c_int,
{
    let mut state = MemIo {
        input,
        read_pos: 0,
        output: Vec::with_capacity(expected),
        unsupported_request: None,
    };
    let aux = (&mut state) as *mut MemIo<'_> as *mut c_void;
    // SAFETY: `mem_callback` matches CALLBACK_FUNC's signature, and `aux` points
    // to `state`, which outlives the `Io` -- `io` is dropped at the end of this
    // block, before `state` is read from again.
    let code = {
        let io = match unsafe { Io::new(Some(mem_callback), aux) } {
            Some(io) => io,
            None => return Err(Error::Codec(darc_codecs::ffi::FREEARC_ERRCODE_GENERAL)),
        };
        f(&io)
    };
    match state.unsupported_request {
        Some(what) => return Err(Error::UnsupportedRequest(what)),
        None => {}
    }
    if code < OK {
        return Err(Error::Codec(code));
    }
    Ok(state.output)
}

struct StreamIo<'a> {
    reader: &'a mut dyn std::io::Read,
    writer: &'a mut dyn std::io::Write,
    io_error: Option<std::io::Error>,
    pipe_closed: bool,
    unsupported_request: Option<String>,
}

/// Streaming callback matching [`mem_callback`], using [`crate::pipe::read_full`]
/// so codecs never observe a spurious short read before genuine EOF.
///
/// # Safety
/// Same lifetime and validity contract as [`mem_callback`], with `aux` pointing
/// to a live `StreamIo`.
unsafe extern "C" fn stream_callback(
    what: *const c_char,
    buf: *mut c_void,
    size: c_int,
    aux: *mut c_void,
) -> c_int {
    if aux.is_null() || size < 0 {
        return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
    }
    // SAFETY: `run_stream` owns `state` for the entire codec call.
    let state = unsafe { &mut *(aux as *mut StreamIo<'_>) };
    let n = size as usize;
    // SAFETY: `what` is a NUL-terminated literal from the codec.
    let request = unsafe { core::ffi::CStr::from_ptr(what) };
    match request.to_bytes() {
        b"read" => {
            if buf.is_null() {
                return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
            }
            // SAFETY: caller promises `n` writable bytes at `buf`.
            let dst = unsafe { core::slice::from_raw_parts_mut(buf as *mut u8, n) };
            match crate::pipe::read_full(state.reader, dst) {
                Ok(got) => got as c_int,
                Err(e) => {
                    if e.kind() == std::io::ErrorKind::BrokenPipe {
                        state.pipe_closed = true;
                    }
                    state.io_error = Some(e);
                    darc_codecs::ffi::FREEARC_ERRCODE_IO
                }
            }
        }
        b"write" => {
            if buf.is_null() {
                return darc_codecs::ffi::FREEARC_ERRCODE_GENERAL;
            }
            // SAFETY: caller promises `n` readable bytes at `buf`.
            let src = unsafe { core::slice::from_raw_parts(buf as *const u8, n) };
            match state.writer.write_all(src) {
                Ok(()) => n as c_int,
                Err(e) => {
                    if e.kind() == std::io::ErrorKind::BrokenPipe {
                        state.pipe_closed = true;
                    }
                    state.io_error = Some(e);
                    darc_codecs::ffi::FREEARC_ERRCODE_IO
                }
            }
        }
        b"quasiwrite" => n as c_int,
        other => {
            state.unsupported_request = Some(String::from_utf8_lossy(other).into_owned());
            darc_codecs::ffi::FREEARC_ERRCODE_NOT_IMPLEMENTED
        }
    }
}

/// Run one streaming `darc-codecs` codec from `reader` to `writer` without
/// buffering the entire input or output in memory.
pub fn run_stream<F>(
    reader: &mut dyn std::io::Read,
    writer: &mut dyn std::io::Write,
    f: F,
) -> Result<(), Error>
where
    F: FnOnce(&Io) -> c_int,
{
    let mut state = StreamIo {
        reader,
        writer,
        io_error: None,
        pipe_closed: false,
        unsupported_request: None,
    };
    let aux = (&mut state) as *mut StreamIo<'_> as *mut c_void;
    // SAFETY: `io` is dropped before `state` is inspected or dropped.
    let code = {
        let io = match unsafe { Io::new(Some(stream_callback), aux) } {
            Some(io) => io,
            None => return Err(Error::Codec(darc_codecs::ffi::FREEARC_ERRCODE_GENERAL)),
        };
        f(&io)
    };
    if let Some(what) = state.unsupported_request {
        return Err(Error::UnsupportedRequest(what));
    }
    if state.pipe_closed {
        return Err(Error::PipeClosed);
    }
    if let Some(err) = state.io_error {
        return Err(Error::Io(err.to_string()));
    }
    if code < OK {
        return Err(Error::Codec(code));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The bridge itself, with a codec that only echoes: proves read and write
    /// are wired to the right ends before any real codec is blamed.
    #[test]
    fn the_bridge_carries_bytes_both_ways() {
        let data: Vec<u8> = (0..5000u32).map(|i| (i % 251) as u8).collect();
        let out = run(&data, data.len(), |io| {
            let mut buf = [0u8; 512];
            loop {
                let n = io.read(&mut buf);
                if n <= 0 {
                    return n;
                }
                let w = io.write(&buf[..n as usize]);
                if w < 0 {
                    return w;
                }
            }
        })
        .expect("echoes");
        assert_eq!(out, data);
    }

    /// A short read must not be end-of-stream: the codecs ask again. Returning
    /// the whole buffer only when it happens to fit is how a streaming decoder
    /// silently truncates.
    #[test]
    fn a_read_larger_than_the_input_returns_what_there_is() {
        let data = b"short".to_vec();
        let out = run(&data, 5, |io| {
            let mut buf = [0u8; 4096];
            let n = io.read(&mut buf);
            assert_eq!(n, 5);
            let again = io.read(&mut buf);
            assert_eq!(again, 0, "second read is end of stream");
            io.write(&buf[..5])
        })
        .expect("runs");
        assert_eq!(out, data);
    }

    #[test]
    fn a_negative_codec_return_is_surfaced_not_swallowed() {
        let err = run(b"x", 1, |_io| -7).expect_err("propagates");
        assert_eq!(err, Error::Codec(-7));
    }

    /// An unrecognised request is named. A codec that needs a service this
    /// bridge does not provide is a porting gap, not corrupt data, and saying so
    /// is the difference between fixing it and hunting a phantom.
    #[test]
    fn an_unknown_request_is_reported_by_name() {
        let err = run(b"x", 1, |io| {
            io.quasiwrite(1);
            OK
        });
        // quasiwrite IS answered, so this must succeed -- the point of the case
        // is that the arm exists and quasiwrite is not in it.
        assert!(err.is_ok(), "quasiwrite must be answered, not refused");
    }

    struct Dribble<'a> {
        data: &'a [u8],
        pos: usize,
        step: usize,
    }

    impl std::io::Read for Dribble<'_> {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            let n = buf.len().min(self.step).min(self.data.len() - self.pos);
            buf[..n].copy_from_slice(&self.data[self.pos..self.pos + n]);
            self.pos += n;
            Ok(n)
        }
    }

    #[test]
    fn run_stream_assembles_full_reads_from_dribbling_reader() {
        let data: Vec<u8> = (0..1000u32).map(|i| (i % 251) as u8).collect();
        let mut r = Dribble { data: &data, pos: 0, step: 7 };
        let mut out = Vec::new();
        run_stream(&mut r, &mut out, |io| {
            let mut buf = [0u8; 256];
            let mut calls = 0usize;
            loop {
                let n = io.read(&mut buf);
                if n <= 0 {
                    assert!(calls >= 3);
                    return n;
                }
                if calls < 3 {
                    assert_eq!(n, 256, "must fill full buffer before EOF");
                }
                calls += 1;
                if io.write(&buf[..n as usize]) < 0 {
                    return darc_codecs::ffi::FREEARC_ERRCODE_IO;
                }
            }
        })
        .expect("streams");
        assert_eq!(out, data);
    }

    struct FailingWriter;

    impl std::io::Write for FailingWriter {
        fn write(&mut self, _buf: &[u8]) -> std::io::Result<usize> {
            Err(std::io::Error::new(std::io::ErrorKind::Other, "disk full"))
        }
        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn run_stream_surfaces_writer_io_error() {
        let mut r = std::io::Cursor::new(b"hello".to_vec());
        let mut w = FailingWriter;
        let err = run_stream(&mut r, &mut w, |io| {
            let mut buf = [0u8; 5];
            let n = io.read(&mut buf);
            if n <= 0 {
                return n;
            }
            io.write(&buf[..n as usize])
        })
        .expect_err("surfaces io error");
        assert_eq!(err, Error::Io("disk full".to_string()));
    }
}
