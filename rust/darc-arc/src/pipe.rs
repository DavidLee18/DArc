//! Bounded buffer-recycling pipe, full-read helper, and `--cache` sizing.
//!
//! FreeArc streams files and solid-block stages through a bounded buffer pool
//! (`makeFileCache (opt_cache command)` in `ArcvProcessRead.hs`) so peak memory
//! is controlled by `--cache` rather than by input size. This module supplies
//! that pool for `darc`'s compression and decompression pipelines.
//!
//! # Deadlock freedom
//!
//! Each [`bounded_pipe`] creates two unbounded `mpsc` channels: a forward
//! channel carrying `(buffer, len)` or `Eof`, and a recycle channel pre-seeded
//! with `slots` reusable buffers. Neither `send` can ever block; the producer
//! waits only when all `slots` buffers are in flight in the recycle channel.
//!
//! Dropping a [`PipeWriter`] without calling [`PipeWriter::finish`] closes the
//! forward channel without sending `Msg::Eof`. [`PipeReader`] reports that as
//! [`std::io::ErrorKind::BrokenPipe`] so a failed upstream stage can never be
//! mistaken for a clean end of stream.

use std::io::{self, Read, Write};
use std::sync::mpsc;

/// Hard lower bound for the cache budget (256 KiB).
pub const MIN_CACHE_BYTES: usize = 256 * 1024;
/// Default lower clamp when `--cache` is unset (1 MiB, `Cmdline.hs:360`).
pub const DEFAULT_MIN_CACHE: u64 = 1024 * 1024;
/// Default upper clamp when `--cache` is unset (16 MiB, `Cmdline.hs:361`).
pub const DEFAULT_MAX_CACHE: u64 = 16 * 1024 * 1024;
/// Chunk size used by bounded pipe buffers and streaming copies (256 KiB).
pub const PIPE_CHUNK_SIZE: usize = 256 * 1024;

#[cfg(target_pointer_width = "32")]
const MAX_CACHE_BYTES: u64 = 256 * 1024 * 1024;
#[cfg(not(target_pointer_width = "32"))]
const MAX_CACHE_BYTES: u64 = (usize::MAX / 4) as u64;

/// Resolve the `--cache` CLI value into a byte budget.
///
/// Matches `Cmdline.hs:360-369`:
/// - `"--"` (unset): `(ram / 2 - comp_mem)` clamped to `1 MiB..=16 MiB` (or
///   `16 MiB` when `ram == 0`).
/// - `"-"`: minimal cache (`MIN_CACHE_BYTES`).
/// - explicit percentage when `ram == 0`: refused.
/// - anything else: parsed with [`crate::memlimit::parse_mem_with_percents`].
pub fn resolve_cache_bytes(ram: u64, comp_mem: u64, spec: &str) -> Result<usize, String> {
    let raw = match spec {
        "--" => {
            if ram > 0 {
                (ram / 2)
                    .saturating_sub(comp_mem)
                    .clamp(DEFAULT_MIN_CACHE, DEFAULT_MAX_CACHE)
            } else {
                DEFAULT_MAX_CACHE
            }
        }
        "-" => MIN_CACHE_BYTES as u64,
        s => {
            let suffix = s
                .chars()
                .skip_while(char::is_ascii_digit)
                .next()
                .map(|c| c.to_ascii_lowercase());
            if matches!(suffix, Some('%') | Some('p')) && ram == 0 {
                return Err(format!(
                    "--cache={s}: this platform does not report physical memory, \
                     so a percentage cannot be resolved. Give an explicit size."
                ));
            }
            match crate::memlimit::parse_mem_with_percents(ram, s) {
                Some(v) => v,
                None => {
                    return Err(format!(
                        "--cache={s}: not a memory size (N, Nb, Nk, Nm, Ng, Nt, N^, N%, -)"
                    ));
                }
            }
        }
    };
    let clamped = raw.clamp(MIN_CACHE_BYTES as u64, MAX_CACHE_BYTES);
    Ok(clamped as usize)
}

/// Read until `buf` is completely filled or genuine EOF is reached.
///
/// DArc's codec callback contract (`Compression.h:65-98`) treats a short read
/// as EOF or an I/O error rather than asking again, so every streaming adapter
/// into `darc-codecs` and `darc-lzma` must assemble full reads here.
pub fn read_full<R: Read + ?Sized>(r: &mut R, buf: &mut [u8]) -> io::Result<usize> {
    let mut filled = 0usize;
    while filled < buf.len() {
        match r.read(&mut buf[filled..]) {
            Ok(0) => break,
            Ok(n) => filled += n,
            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        }
    }
    Ok(filled)
}

enum Msg {
    Data(Vec<u8>, usize),
    Eof,
}

/// Producer end of a bounded buffer-recycling pipe.
pub struct PipeWriter {
    tx: mpsc::Sender<Msg>,
    recycle_rx: mpsc::Receiver<Vec<u8>>,
    chunk_size: usize,
    staging: Option<Vec<u8>>,
    staged: usize,
}

/// Consumer end of a bounded buffer-recycling pipe.
pub struct PipeReader {
    rx: mpsc::Receiver<Msg>,
    recycle_tx: mpsc::Sender<Vec<u8>>,
    current: Option<(Vec<u8>, usize, usize)>,
    eof: bool,
}

/// Create a bounded buffer-recycling pipe holding at most `budget` bytes in
/// flight (always at least 2 slots of `chunk_size` bytes).
pub fn bounded_pipe(budget: usize, chunk_size: usize) -> (PipeWriter, PipeReader) {
    let chunk_size = chunk_size.max(1);
    let slots = (budget / chunk_size).max(2);
    let (tx, rx) = mpsc::channel::<Msg>();
    let (recycle_tx, recycle_rx) = mpsc::channel::<Vec<u8>>();
    for _ in 0..slots {
        drop(recycle_tx.send(vec![0u8; chunk_size]));
    }
    (
        PipeWriter {
            tx,
            recycle_rx,
            chunk_size,
            staging: None,
            staged: 0,
        },
        PipeReader {
            rx,
            recycle_tx,
            current: None,
            eof: false,
        },
    )
}

impl PipeWriter {
    fn take_buf(&mut self) -> io::Result<Vec<u8>> {
        if let Some(buf) = self.staging.take() {
            return Ok(buf);
        }
        match self.recycle_rx.recv() {
            Ok(mut buf) => {
                if buf.len() != self.chunk_size {
                    buf.resize(self.chunk_size, 0);
                }
                self.staged = 0;
                Ok(buf)
            }
            Err(_) => Err(io::Error::new(
                io::ErrorKind::BrokenPipe,
                "downstream stage stopped",
            )),
        }
    }

    fn flush_staging(&mut self) -> io::Result<()> {
        if let Some(buf) = self.staging.take() {
            let len = self.staged;
            self.staged = 0;
            if len == 0 {
                // Nothing buffered; return the slot immediately.
                drop(self.tx.send(Msg::Data(buf, 0)));
                return Ok(());
            }
            self.tx.send(Msg::Data(buf, len)).map_err(|_| {
                io::Error::new(io::ErrorKind::BrokenPipe, "downstream stage stopped")
            })?;
        }
        Ok(())
    }

    /// Flush any buffered bytes and signal a clean end of stream.
    ///
    /// Dropping [`PipeWriter`] without calling `finish` signals an abnormal
    /// upstream termination (`BrokenPipe`) to the reader.
    pub fn finish(mut self) -> io::Result<()> {
        self.flush_staging()?;
        // Self-terminating downstream codecs (such as `rep` and LZMA) may
        // legitimately return Ok(()) and drop `PipeReader` as soon as the final
        // data chunk is consumed, without reading `Msg::Eof`. If downstream
        // instead errored, that stage already carries the real error.
        drop(self.tx.send(Msg::Eof));
        Ok(())
    }
}

impl Write for PipeWriter {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        if data.is_empty() {
            return Ok(0);
        }
        let mut written = 0usize;
        while written < data.len() {
            let mut buf = self.take_buf()?;
            let space = buf.len() - self.staged;
            let take = space.min(data.len() - written);
            buf[self.staged..self.staged + take].copy_from_slice(&data[written..written + take]);
            self.staged += take;
            written += take;
            if self.staged == buf.len() {
                let len = self.staged;
                self.staged = 0;
                self.tx.send(Msg::Data(buf, len)).map_err(|_| {
                    io::Error::new(io::ErrorKind::BrokenPipe, "downstream stage stopped")
                })?;
            } else {
                self.staging = Some(buf);
            }
        }
        Ok(written)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.flush_staging()
    }
}

impl Read for PipeReader {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        if out.is_empty() || self.eof {
            return Ok(0);
        }
        loop {
            if let Some((mut buf, pos, len)) = self.current.take() {
                let avail = len - pos;
                let take = avail.min(out.len());
                out[..take].copy_from_slice(&buf[pos..pos + take]);
                let new_pos = pos + take;
                if new_pos < len {
                    self.current = Some((buf, new_pos, len));
                } else {
                    buf.fill(0);
                    drop(self.recycle_tx.send(buf));
                }
                return Ok(take);
            }
            match self.rx.recv() {
                Ok(Msg::Data(buf, 0)) => {
                    drop(self.recycle_tx.send(buf));
                    continue;
                }
                Ok(Msg::Data(buf, len)) => {
                    self.current = Some((buf, 0, len));
                }
                Ok(Msg::Eof) => {
                    self.eof = true;
                    return Ok(0);
                }
                Err(_) => {
                    return Err(io::Error::new(
                        io::ErrorKind::BrokenPipe,
                        "upstream stage failed",
                    ));
                }
            }
        }
    }
}

impl Drop for PipeReader {
    fn drop(&mut self) {
        if let Some((buf, _, _)) = self.current.take() {
            drop(self.recycle_tx.send(buf));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resolve_cache_bytes_handles_defaults_dash_and_errors() {
        const MB: u64 = 1024 * 1024;
        assert_eq!(resolve_cache_bytes(0, 0, "--"), Ok(DEFAULT_MAX_CACHE as usize));
        assert_eq!(resolve_cache_bytes(4 * MB, 0, "--"), Ok(2 * MB as usize));
        assert_eq!(resolve_cache_bytes(1024 * MB, 0, "--"), Ok(DEFAULT_MAX_CACHE as usize));
        assert_eq!(resolve_cache_bytes(2 * MB, 10 * MB, "--"), Ok(DEFAULT_MIN_CACHE as usize));
        assert_eq!(resolve_cache_bytes(0, 0, "-"), Ok(MIN_CACHE_BYTES));
        assert_eq!(resolve_cache_bytes(0, 0, "4"), Ok(4 * MB as usize));
        assert_eq!(resolve_cache_bytes(0, 0, "4M"), Ok(4 * MB as usize));
        assert_eq!(resolve_cache_bytes(0, 0, "20^"), Ok(MB as usize));
        assert_eq!(resolve_cache_bytes(16 * MB, 0, "25%"), Ok(4 * MB as usize));
        assert_eq!(resolve_cache_bytes(16 * MB, 0, "25P"), Ok(4 * MB as usize));
        assert_eq!(resolve_cache_bytes(0, 0, "1k"), Ok(MIN_CACHE_BYTES));
        assert!(resolve_cache_bytes(0, 0, "25%").is_err());
        assert!(resolve_cache_bytes(0, 0, "25P").is_err());
        assert!(resolve_cache_bytes(0, 0, "bogus").is_err());
    }

    #[test]
    fn bounded_pipe_round_trips_more_than_budget() {
        let data: Vec<u8> = (0..100_000u32).map(|i| (i.wrapping_mul(37) >> 3) as u8).collect();
        let (mut tx, mut rx) = bounded_pipe(4096, 1024);
        let expected = data.clone();
        let producer = std::thread::spawn(move || {
            for chunk in expected.chunks(777) {
                tx.write_all(chunk).expect("writes");
            }
            tx.finish().expect("finishes");
        });
        let mut got = Vec::new();
        rx.read_to_end(&mut got).expect("reads");
        producer.join().expect("joins");
        assert_eq!(got, data);
    }

    #[test]
    fn dropping_writer_without_finish_reports_broken_pipe() {
        let (mut tx, mut rx) = bounded_pipe(4096, 1024);
        let producer = std::thread::spawn(move || {
            tx.write_all(b"partial").expect("writes");
            // Intentionally drop without calling finish().
        });
        let mut got = Vec::new();
        let err = rx.read_to_end(&mut got).expect_err("must report broken pipe");
        assert_eq!(err.kind(), io::ErrorKind::BrokenPipe);
        producer.join().expect("joins");
    }

    #[test]
    fn dropping_reader_early_unblocks_writer_with_broken_pipe() {
        let (mut tx, rx) = bounded_pipe(2048, 1024);
        drop(rx);
        let big = vec![42u8; 16 * 1024];
        let err = tx.write_all(&big).expect_err("must report broken pipe");
        assert_eq!(err.kind(), io::ErrorKind::BrokenPipe);
    }

    struct Dribble<'a> {
        data: &'a [u8],
        pos: usize,
        step: usize,
    }

    impl Read for Dribble<'_> {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let n = buf.len().min(self.step).min(self.data.len() - self.pos);
            buf[..n].copy_from_slice(&self.data[self.pos..self.pos + n]);
            self.pos += n;
            Ok(n)
        }
    }

    #[test]
    fn read_full_assembles_short_reads_until_buffer_full_or_eof() {
        let src: Vec<u8> = (0..50u8).collect();
        let mut r = Dribble { data: &src, pos: 0, step: 7 };
        let mut buf = [0u8; 32];
        assert_eq!(read_full(&mut r, &mut buf).expect("first"), 32);
        assert_eq!(&buf, &src[..32]);
        assert_eq!(read_full(&mut r, &mut buf).expect("second"), 18);
        assert_eq!(&buf[..18], &src[32..50]);
        assert_eq!(read_full(&mut r, &mut buf).expect("eof"), 0);
    }

    #[test]
    fn finish_succeeds_if_reader_drops_after_consuming_final_data() {
        let (mut tx, mut rx) = bounded_pipe(4096, 1024);
        let (sent_tx, sent_rx) = mpsc::channel();
        let (dropped_tx, dropped_rx) = mpsc::channel();
        let producer = std::thread::spawn(move || {
            tx.write_all(b"payload\x00").expect("writes");
            tx.flush().expect("flushes");
            sent_tx.send(()).expect("signals sent");
            dropped_rx.recv().expect("waits for drop");
            assert!(tx.finish().is_ok());
        });
        sent_rx.recv().expect("waits for sent");
        let mut buf = [0u8; 8];
        rx.read_exact(&mut buf).expect("reads sentinel");
        assert_eq!(&buf, b"payload\x00");
        drop(rx);
        dropped_tx.send(()).expect("signals dropped");
        producer.join().expect("joins");
    }
}
