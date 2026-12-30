//! Writing an archive — the inverse of [`crate::block`] and
//! [`crate::directory`].
//!
//! The layout, from `ArcCreate.hs` and confirmed against archives the reference
//! writes:
//!
//! ```text
//!   HEADER_BLOCK  + descriptor      the archive signature and version
//!   DATA_BLOCK...                   no descriptors -- the directory locates them
//!   DIR_BLOCK     + descriptor
//!   FOOTER_BLOCK  + descriptor      the list of every block above
//! ```
//!
//! A **descriptor follows every block except a data block**
//! (`ArhiveStructure.hs:7`), and carries the block's own CRC plus a CRC of
//! itself. That is what makes an archive readable backwards from EOF and
//! recoverable when the middle is damaged.

use crate::block::{ArchiveBlock, BlockType, SIGNATURE};
use crate::bytestream::OutStream;
use crate::crc;
use crate::directory::Entry;

/// `aARCHIVE_VERSION = make4byte 0 0 5 1` (`Options.hs:322`) — wire format 0.51.
pub const ARCHIVE_VERSION: u32 = 0 + 256 * (0 + 256 * (5 + 256));

/// `aNO_COMPRESSION = [aSTORING]`.
pub fn no_compression() -> Vec<String> {
    vec!["storing".to_string()]
}

/// `archiveWriteHeaderBlock` — the signature and version, eight bytes.
pub fn header_block() -> Vec<u8> {
    let mut o = OutStream::new();
    o.u32(SIGNATURE);
    o.u32(ARCHIVE_VERSION);
    o.into_bytes()
}

/// `archiveWriteBlockDescriptor` — the descriptor for one service block, plus
/// the CRC of the descriptor itself.
///
/// `arcpos` is where the descriptor will sit, and the block's position is stored
/// as `arcpos - compsize`, i.e. implicitly: the descriptor immediately follows
/// the data it describes.
pub fn descriptor(block: &ArchiveBlock) -> Vec<u8> {
    let mut o = OutStream::new();
    o.u32(SIGNATURE);
    assert!(o.varint(block.block_type as u64), "block type is unrepresentable");
    o.compressor(&block.compressor);
    assert!(o.varint(block.orig_size), "block size is unrepresentable");
    assert!(o.varint(block.comp_size), "block size is unrepresentable");
    o.crc(block.crc);
    let body = o.into_bytes();
    let mut out = body.clone();
    out.extend_from_slice(&crc::calc(&body).to_le_bytes());
    out
}

/// `archiveWriteDir` — one directory block's uncompressed bytes.
///
/// `arcpos` is where the directory block itself will start; the data blocks'
/// positions are stored relative to it.
///
/// The layout is column-wise and two fields are *not* written: a file's block
/// membership comes from the per-block counts, and its offset within the block
/// from the running sum of the sizes before it.
pub fn directory_block(arcpos: u64, blocks: &[ArchiveBlock], entries: &[Entry]) -> Vec<u8> {
    let mut o = OutStream::new();

    // 1. The block descriptions.
    assert!(o.varint(blocks.len() as u64));
    for b in blocks {
        assert!(o.varint(b.files.unwrap_or(0) as u64));
    }
    for b in blocks {
        o.compressor(&b.compressor);
    }
    for b in blocks {
        // blEncodePosRelativeTo arcpos block = arcpos - blPos block
        assert!(o.varint(arcpos.saturating_sub(b.pos)));
    }
    for b in blocks {
        assert!(o.varint(b.comp_size));
    }

    // 2. The directory names, deduplicated, in first-seen order --
    //    `enumDirectories` assigns numbers as it walks the file list, so the
    //    order is the file order and not a sorted one.
    let mut dir_names: Vec<String> = Vec::new();
    let mut dir_of: Vec<u64> = Vec::with_capacity(entries.len());
    for e in entries {
        let parent = match e.stored_name.rfind('/') {
            Some(i) => e.stored_name[..i].to_string(),
            None => String::new(),
        };
        let idx = match dir_names.iter().position(|d| *d == parent) {
            Some(i) => i,
            None => {
                dir_names.push(parent);
                dir_names.len() - 1
            }
        };
        dir_of.push(idx as u64);
    }
    assert!(o.varint(dir_names.len() as u64));
    for d in &dir_names {
        o.string(d);
    }

    // 3. One column per field.
    for e in entries {
        let base = match e.stored_name.rfind('/') {
            Some(i) => &e.stored_name[i + 1..],
            None => e.stored_name.as_str(),
        };
        o.string(base);
    }
    for d in &dir_of {
        assert!(o.varint(*d));
    }
    for e in entries {
        assert!(o.varint(e.size));
    }
    for e in entries {
        o.i64(e.time);
    }
    for e in entries {
        o.bool(e.is_dir);
    }
    for e in entries {
        o.crc(e.crc);
    }

    // 4. aTAG_END: no optional fields are defined yet.
    assert!(o.varint(0));
    o.into_bytes()
}

/// `archiveWriteFooterBlock` — the list of every service block, and the archive
/// comment.
///
/// `arcpos` is where the footer block starts; every listed block's position is
/// stored relative to it. Reading it back with the DESCRIPTOR's position instead
/// shifts every block in the archive by the footer's packed size, silently.
/// `autorun` is this port's own trailing field (see `block::FooterBlock`). It is
/// written **only when non-empty**, so an archive created without `--autorun`
/// has a footer byte-identical to one from before the field existed — which is
/// what keeps every recorded `ref` case in `arc-golden-check.sh` valid.
pub fn footer_block(
    arcpos: u64,
    blocks: &[ArchiveBlock],
    locked: bool,
    comment: &str,
    recovery: &str,
    autorun: &str,
) -> Vec<u8> {
    let mut o = OutStream::new();
    assert!(o.varint(blocks.len() as u64));
    for b in blocks {
        assert!(o.varint(b.block_type as u64));
        o.compressor(&b.compressor);
        assert!(o.varint(arcpos.saturating_sub(b.pos)));
        assert!(o.varint(b.orig_size));
        assert!(o.varint(b.comp_size));
        o.crc(b.crc);
    }
    o.bool(locked);
    // The pre-UTF-8 comment, always written as an empty list.
    assert!(o.varint(0));
    o.string(recovery);
    let utf8 = comment.as_bytes();
    assert!(o.varint(utf8.len() as u64));
    for b in utf8 {
        o.u8(*b);
    }
    if !autorun.is_empty() {
        o.string(autorun);
    }
    o.into_bytes()
}

/// Buffered read/write/seek wrapper around a file so streaming writes batch
/// syscalls while recovery records can flush, seek to 0, read back, and append.
pub struct BufRwFile {
    file: std::fs::File,
    buf: Vec<u8>,
}

impl BufRwFile {
    const CAP: usize = 256 * 1024;

    pub fn new(file: std::fs::File) -> Self {
        BufRwFile { file, buf: Vec::with_capacity(Self::CAP) }
    }

    pub fn into_inner(mut self) -> std::io::Result<std::fs::File> {
        use std::io::Write;
        self.flush()?;
        Ok(self.file)
    }

    fn flush_buf(&mut self) -> std::io::Result<()> {
        use std::io::Write;
        if !self.buf.is_empty() {
            self.file.write_all(&self.buf)?;
            self.buf.clear();
        }
        Ok(())
    }
}

impl std::io::Write for BufRwFile {
    fn write(&mut self, data: &[u8]) -> std::io::Result<usize> {
        if data.len() >= Self::CAP {
            self.flush_buf()?;
            return self.file.write(data);
        }
        if self.buf.len().saturating_add(data.len()) > Self::CAP {
            self.flush_buf()?;
        }
        self.buf.extend_from_slice(data);
        Ok(data.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.flush_buf()?;
        self.file.flush()
    }
}

impl std::io::Read for BufRwFile {
    fn read(&mut self, dst: &mut [u8]) -> std::io::Result<usize> {
        self.flush_buf()?;
        self.file.read(dst)
    }
}

impl std::io::Seek for BufRwFile {
    fn seek(&mut self, pos: std::io::SeekFrom) -> std::io::Result<u64> {
        self.flush_buf()?;
        self.file.seek(pos)
    }
}

/// Accumulates an archive, tracking each block's position as it goes.
///
/// Defaults to an in-memory `Cursor<Vec<u8>>` for unit tests and small callers;
/// CLI archive creation streams directly into a [`BufRwFile`] via
/// [`Writer::with_encryption_to`].
pub struct Writer<W = std::io::Cursor<Vec<u8>>> {
    out: W,
    bytes_written: u64,
    /// Service blocks, in the order the footer must list them.
    service: Vec<ArchiveBlock>,
    /// The canonical `-ae` chain, e.g. `["aes-256/ctr:n1000:r0"]`. Only
    /// consulted when a password is set.
    encryption_algorithm: Vec<String>,
    /// `opt_data_password` — empty means data blocks go in unencrypted.
    data_password: Vec<u8>,
    /// The chain for DIRECTORY and FOOTER blocks -- `-dm`, or the "0" three
    /// of the -s presets carry.
    dir: Vec<String>,
    /// `opt_headers_password` — likewise for the directory and footer blocks.
    headers_password: Vec<u8>,
    /// Optional ML-KEM-1024 public encapsulation key for data blocks (`--pubkey`).
    data_pubkey: Option<Vec<u8>>,
    /// Optional ML-KEM-1024 public encapsulation key for directory/footer blocks (`--hpubkey`).
    headers_pubkey: Option<Vec<u8>>,
    /// `--autorun` — this port's own footer field. Empty writes nothing at all.
    autorun: String,
    /// Whether an SFX module was prepended, so a caller can refuse an
    /// `--autorun` that nothing would ever run.
    has_sfx: bool,
}

impl Default for Writer<std::io::Cursor<Vec<u8>>> {
    fn default() -> Self {
        Self::new()
    }
}

impl Writer<std::io::Cursor<Vec<u8>>> {
    pub fn new() -> Self {
        Self::with_encryption_to(std::io::Cursor::new(Vec::new()), Vec::new(), Vec::new(), Vec::new())
    }

    /// A writer that encrypts. `algorithm` is the canonical `-ae` chain, and
    /// either password may be empty to leave that half of the archive in the
    /// clear — `-p` without `-hp` is exactly that case.
    pub fn with_encryption(
        algorithm: Vec<String>,
        data_password: Vec<u8>,
        headers_password: Vec<u8>,
    ) -> Self {
        Self::with_encryption_to(
            std::io::Cursor::new(Vec::new()),
            algorithm,
            data_password,
            headers_password,
        )
    }

    /// Prepend an SFX module — `writeSFX` (`ArcCreate.hs:323`).
    ///
    /// Must be called before [`write_header`](Self::write_header): the stub
    /// goes at offset 0 and everything else after it. Block positions are
    /// absolute, so they all shift — but the footer stores them RELATIVE to
    /// itself (`arcpos - blPos`), so the encoded values are unchanged and only
    /// `ftSFXSize`, which a reader derives from the first block's position,
    /// differs.
    pub fn write_sfx(&mut self, module: &[u8]) {
        assert!(self.bytes_written == 0, "the SFX module must go before everything else");
        // An empty module is `-sfx--` copying a stub the input archive did not
        // have, which leaves a plain archive rather than an SFX one.
        self.has_sfx = self.has_sfx || !module.is_empty();
        self.out.get_mut().extend_from_slice(module);
        self.bytes_written = self.bytes_written.saturating_add(module.len() as u64);
    }

    /// The archive signature. Stored, not compressed -- it is the eight bytes a
    /// reader identifies the file by.
    pub fn write_header(&mut self) {
        let body = header_block();
        self.service_block(BlockType::Header, &body, no_compression());
    }

    /// A data block: bytes only, no descriptor. Returns the block record the
    /// directory will describe it with.
    pub fn write_data(
        &mut self,
        body: &[u8],
        compressor: Vec<String>,
        files: usize,
    ) -> Result<ArchiveBlock, crate::decompress::Error> {
        let real = compressor.clone();
        self.write_compressed_data(body, compressor, real, files)
    }

    /// A data block whose bytes are COMPRESSED with `compressor`.
    pub fn write_compressed_data(
        &mut self,
        body: &[u8],
        compressor: Vec<String>,
        real_compressor: Vec<String>,
        files: usize,
    ) -> Result<ArchiveBlock, crate::decompress::Error> {
        let (real_suffix, stored_suffix) = self
            .encryption_for(BlockType::Data)
            .map_err(|e| crate::decompress::Error::BadMethod(e.to_string()))?;
        let mut real = real_compressor;
        real.extend(real_suffix);
        let mut compressor = compressor;
        compressor.extend(stored_suffix);
        let packed = crate::decompress::compress_chain(&real, body)?;
        let pos = self.pos();
        self.out.get_mut().extend_from_slice(&packed);
        self.bytes_written = self.bytes_written.saturating_add(packed.len() as u64);
        Ok(ArchiveBlock {
            block_type: BlockType::Data,
            compressor,
            pos,
            orig_size: body.len() as u64,
            comp_size: packed.len() as u64,
            crc: 0,
            files: Some(files),
        })
    }

    /// A data block copied VERBATIM from an input archive — `CopySolidBlock`
    /// (`ArcvProcessRead.hs:137`).
    pub fn write_copied_data(
        &mut self,
        packed: &[u8],
        orig_size: u64,
        compressor: Vec<String>,
        files: usize,
    ) -> ArchiveBlock {
        let pos = self.pos();
        self.out.get_mut().extend_from_slice(packed);
        self.bytes_written = self.bytes_written.saturating_add(packed.len() as u64);
        ArchiveBlock {
            block_type: BlockType::Data,
            compressor,
            pos,
            orig_size,
            comp_size: packed.len() as u64,
            crc: 0,
            files: Some(files),
        }
    }

    /// The directory block, describing `blocks`.
    pub fn write_directory(&mut self, blocks: &[ArchiveBlock], entries: &[Entry]) {
        let body = directory_block(self.pos(), blocks, entries);
        self.service_block(BlockType::Dir, &body, self.dirc());
    }

    /// `--nodir`: everything written so far and nothing more.
    pub fn into_data_only(self) -> Vec<u8> {
        self.out.into_inner()
    }

    pub fn finish(mut self, comment: &str, recovery: &str, locked: bool) -> Vec<u8> {
        let blocks = self.service.clone();
        let body = footer_block(self.pos(), &blocks, locked, comment, recovery, &self.autorun);
        self.service_block(BlockType::Footer, &body, self.dirc());
        self.out.into_inner()
    }

    /// As [`finish`](Self::finish), but adding recovery records.
    pub fn finish_with_recovery(
        mut self,
        comment: &str,
        recovery: &str,
        locked: bool,
        mem_limit: u64,
    ) -> Option<Vec<u8>> {
        let blocks = self.service.clone();
        let body = footer_block(self.pos(), &blocks, locked, comment, "", &self.autorun);
        self.service_block(BlockType::Footer, &body, self.dirc());

        let rr_pos = self.pos();
        let g = crate::recovery::geometry(recovery, rr_pos, mem_limit)?;

        let protected = self.out.get_ref().clone();
        let sectors_len = g.rec_sectors * g.sector_size;
        let bodies = crate::recovery::build(&g, &protected, 0);
        let r0 = crate::recovery::block(rr_pos, &bodies.sectors);
        assert_eq!(bodies.sectors.len() as u64, sectors_len);
        self.out.get_mut().extend_from_slice(&bodies.sectors);
        let d0 = descriptor(&r0);
        self.out.get_mut().extend_from_slice(&d0);
        self.bytes_written = self
            .bytes_written
            .saturating_add(bodies.sectors.len() as u64)
            .saturating_add(d0.len() as u64);

        let crcs_pos = self.pos();
        let bodies = crate::recovery::build(&g, &protected, crcs_pos);
        let r1 = crate::recovery::block(crcs_pos, &bodies.crcs);
        self.out.get_mut().extend_from_slice(&bodies.crcs);
        let d1 = descriptor(&r1);
        self.out.get_mut().extend_from_slice(&d1);
        self.bytes_written = self
            .bytes_written
            .saturating_add(bodies.crcs.len() as u64)
            .saturating_add(d1.len() as u64);

        let mut blocks = blocks;
        blocks.push(r0);
        blocks.push(r1);
        let body = footer_block(self.pos(), &blocks, locked, comment, recovery, &self.autorun);
        self.service_block(BlockType::Footer, &body, self.dirc());
        Some(self.out.into_inner())
    }

    fn service_block(&mut self, block_type: BlockType, body: &[u8], compressor: Vec<String>) {
        let (real_suffix, stored_suffix) = match self.encryption_for(block_type) {
            Ok(pair) => pair,
            Err(e) => panic!("cannot encrypt a {block_type:?} block: {e}"),
        };
        let mut real = compressor.clone();
        real.extend(real_suffix);
        let mut compressor = compressor;
        compressor.extend(stored_suffix);
        let packed = match crate::decompress::compress_chain(&real, body) {
            Ok(p) => p,
            Err(e) => panic!("cannot compress a {block_type:?} block with {compressor:?}: {e}"),
        };
        let pos = self.pos();
        self.out.get_mut().extend_from_slice(&packed);
        let block = ArchiveBlock {
            block_type,
            compressor,
            pos,
            orig_size: body.len() as u64,
            comp_size: packed.len() as u64,
            crc: crc::calc(body),
            files: None,
        };
        let descr = descriptor(&block);
        self.out.get_mut().extend_from_slice(&descr);
        self.bytes_written = self
            .bytes_written
            .saturating_add(packed.len() as u64)
            .saturating_add(descr.len() as u64);
        self.service.push(block);
    }

    /// `aDEFAULT_DIR_COMPRESSION = "lzma:bt4:1m"` (`Options.hs:376`).
    pub fn dir_compressor() -> Vec<String> {
        default_dir_compressor()
    }
}

fn default_dir_compressor() -> Vec<String> {
    vec!["lzma:1mb:mf=BT4".to_string()]
}

impl<W> Writer<W> {
    /// Construct a streaming writer targeting `out`.
    pub fn with_encryption_to(
        out: W,
        algorithm: Vec<String>,
        data_password: Vec<u8>,
        headers_password: Vec<u8>,
    ) -> Self {
        Writer {
            out,
            bytes_written: 0,
            service: Vec::new(),
            encryption_algorithm: algorithm,
            data_password,
            headers_password,
            data_pubkey: None,
            headers_pubkey: None,
            dir: default_dir_compressor(),
            autorun: String::new(),
            has_sfx: false,
        }
    }

    /// Attach optional ML-KEM-1024 public encapsulation keys for data and header blocks.
    pub fn set_pubkeys(&mut self, data_pubkey: Option<Vec<u8>>, headers_pubkey: Option<Vec<u8>>) {
        self.data_pubkey = data_pubkey;
        self.headers_pubkey = headers_pubkey;
    }

    /// Record the command an SFX module should run after extracting itself.
    pub fn set_autorun(&mut self, command: &str) {
        self.autorun = command.to_string();
    }

    /// Was an SFX module prepended?
    pub fn has_sfx(&self) -> bool {
        self.has_sfx
    }

    fn password_for(&self, block_type: BlockType) -> Option<&[u8]> {
        match block_type {
            BlockType::Data => Some(&self.data_password),
            BlockType::Dir | BlockType::Footer => Some(&self.headers_password),
            BlockType::Header | BlockType::Descr | BlockType::Recovery => Some(&[]),
            BlockType::Unknown | BlockType::Unknown2 | BlockType::Unknown3 => None,
        }
    }

    fn pubkey_for(&self, block_type: BlockType) -> Option<&[u8]> {
        match block_type {
            BlockType::Data => self.data_pubkey.as_deref(),
            BlockType::Dir | BlockType::Footer => self.headers_pubkey.as_deref(),
            BlockType::Header
            | BlockType::Descr
            | BlockType::Recovery
            | BlockType::Unknown
            | BlockType::Unknown2
            | BlockType::Unknown3 => None,
        }
    }

    fn encryption_for(
        &self,
        block_type: BlockType,
    ) -> Result<(Vec<String>, Vec<String>), crate::encryption::Error> {
        let password = match self.password_for(block_type) {
            Some(p) => p,
            None => {
                return Err(crate::encryption::Error::BadMethod(format!(
                    "unexpected block type {block_type:?}"
                )))
            }
        };
        let pubkey = self.pubkey_for(block_type);
        if password.is_empty() && pubkey.is_none() {
            return Ok((Vec::new(), Vec::new()));
        }
        crate::encryption::generate_with_pubkey(&self.encryption_algorithm, password, pubkey)
    }

    pub fn pos(&self) -> u64 {
        self.bytes_written
    }

    /// Use a different chain for the directory and footer blocks.
    pub fn set_dir_compressor(&mut self, chain: Vec<String>) {
        self.dir = chain;
    }

    fn dirc(&self) -> Vec<String> {
        self.dir.clone()
    }

    /// How long the archive will be once the footer is on it.
    pub fn projected_len(&self, comment: &str, locked: bool) -> u64 {
        let blocks = self.service.clone();
        let body = footer_block(self.pos(), &blocks, locked, comment, "", &self.autorun);
        let packed = crate::decompress::compress_chain(&self.dirc(), &body)
            .map(|p| p.len())
            .unwrap_or(0) as u64;
        let block = ArchiveBlock {
            block_type: BlockType::Footer,
            compressor: self.dirc(),
            pos: self.pos(),
            orig_size: body.len() as u64,
            comp_size: packed,
            crc: crc::calc(&body),
            files: None,
        };
        let descr = descriptor(&block).len() as u64;
        self.pos() + packed + descr
    }
}

struct CountingWriter<'a, W: ?Sized> {
    inner: &'a mut W,
    count: u64,
}

impl<W: std::io::Write + ?Sized> std::io::Write for CountingWriter<'_, W> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let n = self.inner.write(buf)?;
        self.count = self.count.saturating_add(n as u64);
        Ok(n)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.inner.flush()
    }
}

impl<W: std::io::Write + Send> Writer<W> {
    fn write_all_counted(&mut self, bytes: &[u8]) -> std::io::Result<()> {
        self.out.write_all(bytes)?;
        self.bytes_written = self.bytes_written.saturating_add(bytes.len() as u64);
        Ok(())
    }

    fn service_block_stream(
        &mut self,
        block_type: BlockType,
        body: &[u8],
        compressor: Vec<String>,
    ) -> std::io::Result<()> {
        let (real_suffix, stored_suffix) = match self.encryption_for(block_type) {
            Ok(pair) => pair,
            Err(e) => panic!("cannot encrypt a {block_type:?} block: {e}"),
        };
        let mut real = compressor.clone();
        real.extend(real_suffix);
        let mut compressor = compressor;
        compressor.extend(stored_suffix);
        let packed = match crate::decompress::compress_chain(&real, body) {
            Ok(p) => p,
            Err(e) => panic!("cannot compress a {block_type:?} block with {compressor:?}: {e}"),
        };
        let pos = self.pos();
        self.write_all_counted(&packed)?;
        let block = ArchiveBlock {
            block_type,
            compressor,
            pos,
            orig_size: body.len() as u64,
            comp_size: packed.len() as u64,
            crc: crc::calc(body),
            files: None,
        };
        self.write_all_counted(&descriptor(&block))?;
        self.service.push(block);
        Ok(())
    }

    /// Stream an SFX stub from `reader` before the archive header.
    pub fn write_sfx_from_reader(&mut self, reader: &mut dyn std::io::Read) -> std::io::Result<()> {
        assert!(self.bytes_written == 0, "the SFX module must go before everything else");
        let n = std::io::copy(reader, &mut self.out)?;
        self.has_sfx = self.has_sfx || n > 0;
        self.bytes_written = self.bytes_written.saturating_add(n);
        Ok(())
    }

    /// Record an in-memory SFX stub (such as `old_sfx`) at offset 0.
    pub fn write_sfx_bytes(&mut self, module: &[u8]) -> std::io::Result<()> {
        assert!(self.bytes_written == 0, "the SFX module must go before everything else");
        self.has_sfx = self.has_sfx || !module.is_empty();
        self.write_all_counted(module)
    }

    /// Write the archive header block to the underlying stream.
    pub fn write_header_stream(&mut self) -> std::io::Result<()> {
        let body = header_block();
        self.service_block_stream(BlockType::Header, &body, no_compression())
    }

    /// Write an empty directories block (still encrypted if `-p` is active).
    pub fn write_data_stream_bytes(
        &mut self,
        body: &[u8],
        compressor: Vec<String>,
        files: usize,
        cache_budget: usize,
    ) -> Result<ArchiveBlock, crate::decompress::Error> {
        let real = compressor.clone();
        let mut cursor = std::io::Cursor::new(body);
        self.write_compressed_stream(
            &mut cursor,
            body.len() as u64,
            compressor,
            real,
            files,
            cache_budget,
        )
    }

    /// Stream a data block from `reader` through `real_compressor` straight to
    /// the output sink.
    pub fn write_compressed_stream(
        &mut self,
        reader: &mut (dyn std::io::Read + Send),
        orig_size: u64,
        compressor: Vec<String>,
        real_compressor: Vec<String>,
        files: usize,
        cache_budget: usize,
    ) -> Result<ArchiveBlock, crate::decompress::Error> {
        let (real_suffix, stored_suffix) = self
            .encryption_for(BlockType::Data)
            .map_err(|e| crate::decompress::Error::BadMethod(e.to_string()))?;
        let mut real = real_compressor;
        real.extend(real_suffix);
        let mut compressor = compressor;
        compressor.extend(stored_suffix);
        let pos = self.pos();
        let mut counting = CountingWriter { inner: &mut self.out, count: 0 };
        crate::decompress::compress_chain_stream(&real, reader, &mut counting, cache_budget)?;
        let comp_size = counting.count;
        self.bytes_written = self.bytes_written.saturating_add(comp_size);
        Ok(ArchiveBlock {
            block_type: BlockType::Data,
            compressor,
            pos,
            orig_size,
            comp_size,
            crc: 0,
            files: Some(files),
        })
    }

    /// Copy an already-compressed data block verbatim from `reader`.
    pub fn write_copied_stream(
        &mut self,
        reader: &mut dyn std::io::Read,
        comp_size: u64,
        orig_size: u64,
        compressor: Vec<String>,
        files: usize,
    ) -> std::io::Result<ArchiveBlock> {
        let pos = self.pos();
        let mut limited = std::io::Read::take(reader, comp_size);
        let copied = std::io::copy(&mut limited, &mut self.out)?;
        if copied != comp_size {
            return Err(std::io::Error::new(
                std::io::ErrorKind::UnexpectedEof,
                "input archive is truncated while copying block",
            ));
        }
        self.bytes_written = self.bytes_written.saturating_add(copied);
        Ok(ArchiveBlock {
            block_type: BlockType::Data,
            compressor,
            pos,
            orig_size,
            comp_size: copied,
            crc: 0,
            files: Some(files),
        })
    }

    /// Write the directory block to the underlying stream.
    pub fn write_directory_stream(
        &mut self,
        blocks: &[ArchiveBlock],
        entries: &[Entry],
    ) -> std::io::Result<()> {
        let body = directory_block(self.pos(), blocks, entries);
        self.service_block_stream(BlockType::Dir, &body, self.dirc())
    }

    /// Flush and return the underlying sink (`--nodir`).
    pub fn into_inner_stream(mut self) -> std::io::Result<W> {
        self.out.flush()?;
        Ok(self.out)
    }

    /// Write the footer block, flush, and return the underlying sink.
    pub fn finish_stream(
        mut self,
        comment: &str,
        recovery: &str,
        locked: bool,
    ) -> std::io::Result<W> {
        let blocks = self.service.clone();
        let body = footer_block(self.pos(), &blocks, locked, comment, recovery, &self.autorun);
        self.service_block_stream(BlockType::Footer, &body, self.dirc())?;
        self.out.flush()?;
        Ok(self.out)
    }
}

impl<W: std::io::Read + std::io::Write + std::io::Seek + Send> Writer<W> {
    /// Streaming counterpart to `finish_with_recovery`: writes Footer #1,
    /// flushes, seeks back to 0 to compute recovery sectors and CRCs in a
    /// single pass, seeks back to `rr_pos`, and appends both recovery blocks
    /// plus Footer #2 without copying the archive in RAM.
    pub fn finish_stream_with_recovery(
        mut self,
        comment: &str,
        recovery: &str,
        locked: bool,
        mem_limit: u64,
    ) -> std::io::Result<Option<W>> {
        let blocks = self.service.clone();
        let body = footer_block(self.pos(), &blocks, locked, comment, "", &self.autorun);
        self.service_block_stream(BlockType::Footer, &body, self.dirc())?;
        self.out.flush()?;

        let rr_pos = self.pos();
        let g = match crate::recovery::geometry(recovery, rr_pos, mem_limit) {
            Some(g) => g,
            None => return Ok(None),
        };
        let sectors_len = g.rec_sectors * g.sector_size;

        self.out.seek(std::io::SeekFrom::Start(0))?;
        let bodies = crate::recovery::build_from_reader(&g, &mut self.out, rr_pos, |sectors| {
            let r0 = crate::recovery::block(rr_pos, sectors);
            rr_pos
                .saturating_add(sectors.len() as u64)
                .saturating_add(descriptor(&r0).len() as u64)
        })?;
        assert_eq!(bodies.sectors.len() as u64, sectors_len);

        self.out.seek(std::io::SeekFrom::Start(rr_pos))?;
        let r0 = crate::recovery::block(rr_pos, &bodies.sectors);
        self.write_all_counted(&bodies.sectors)?;
        self.write_all_counted(&descriptor(&r0))?;

        let crcs_pos = self.pos();
        let r1 = crate::recovery::block(crcs_pos, &bodies.crcs);
        self.write_all_counted(&bodies.crcs)?;
        self.write_all_counted(&descriptor(&r1))?;

        let mut blocks = blocks;
        blocks.push(r0);
        blocks.push(r1);
        let body = footer_block(self.pos(), &blocks, locked, comment, recovery, &self.autorun);
        self.service_block_stream(BlockType::Footer, &body, self.dirc())?;
        self.out.flush()?;
        Ok(Some(self.out))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::passwords::Passwords;
    use crate::{archive, block, directory};

    fn entry(name: &str, size: u64, is_dir: bool, crc: u32) -> Entry {
        Entry {
            stored_name: name.to_string(),
            size,
            time: 0,
            is_dir,
            crc,
            block: 0,
            pos_in_block: 0,
        }
    }

    /// The version constant is format. Pin its bytes: make4byte 0 0 5 1 is
    /// little-endian, so the file holds 00 00 05 01.
    #[test]
    fn the_archive_version_is_wire_format_0_51() {
        assert_eq!(ARCHIVE_VERSION.to_le_bytes(), [0, 0, 5, 1]);
        assert_eq!(header_block().len(), 8);
    }

    /// A descriptor this module writes must decode through the reader that
    /// reads the reference's -- the two were written from the same spec, so
    /// this catches a spec misreading in only one direction, but it catches
    /// the writer drifting from the reader outright.
    #[test]
    fn a_written_descriptor_reads_back() {
        let b = ArchiveBlock {
            block_type: BlockType::Dir,
            compressor: vec!["lzma:1mb".to_string()],
            pos: 5000,
            orig_size: 900,
            comp_size: 400,
            crc: 0x1234_5678,
            files: None,
        };
        let d = descriptor(&b);
        // The descriptor sits at pos + comp_size.
        let got = block::read_descriptor(5400, &d).expect("decodes");
        assert_eq!(got, b);
    }

    /// The whole round trip: build an archive in memory and read it back with
    /// the same code path that reads the reference's archives.
    #[test]
    fn a_written_archive_reads_back_through_the_reader() {
        let files: [(&str, &[u8]); 3] = [
            ("a.txt", b"hello"),
            ("sub/b.bin", b"0123456789"),
            ("sub/c.dat", b"xyz"),
        ];
        let mut data = Vec::new();
        let mut entries = Vec::new();
        let mut pos = 0u64;
        for (name, body) in files {
            entries.push(Entry {
                stored_name: name.to_string(),
                size: body.len() as u64,
                time: 1_700_000_000,
                is_dir: false,
                crc: crc::calc(body),
                block: 0,
                pos_in_block: pos,
            });
            data.extend_from_slice(body);
            pos += body.len() as u64;
        }

        let mut w = Writer::new();
        w.write_header();
        let data_block = w.write_data(&data, no_compression(), entries.len()).expect("stores");
        w.write_directory(&[data_block], &entries);
        let archive_bytes = w.finish("", "", false);

        let (base, footer) = archive::read_footer(&archive_bytes, &Passwords::default()).expect("footer");
        assert_eq!(footer.sfx_size, 0, "no SFX stub");
        assert_eq!(base, footer.blocks.last().map(|b| b.pos).unwrap_or(0), "the footer block's own position is what the block list is relative to");
        // header, dir, and the footer's own descriptor.
        assert_eq!(footer.blocks.len(), 3);
        let dir = footer
            .blocks
            .iter()
            .find(|b| b.block_type == BlockType::Dir)
            .expect("a directory block");
        // The directory block is LZMA-compressed, as it is in every archive the
        // reference writes -- -m0 controls the DATA method, not -dm.
        assert_eq!(dir.compressor, Writer::dir_compressor());
        let packed = &archive_bytes[dir.pos as usize..(dir.pos + dir.comp_size) as usize];
        let body = crate::decompress::read_block(
            &dir.compressor,
            packed,
            dir.orig_size as usize,
            dir.crc,
        )
        .expect("directory block decompresses and checks out");
        let d = directory::read_directory(dir.pos, &body).expect("directory decodes");
        assert_eq!(d.entries.len(), 3);
        assert_eq!(d.entries[0].stored_name, "a.txt");
        assert_eq!(d.entries[1].stored_name, "sub/b.bin");
        assert_eq!(d.entries[2].pos_in_block, 15, "5 + 10");
        assert_eq!(d.blocks.len(), 1);
        assert_eq!(d.blocks[0].orig_size, 18);
    }

    /// Directory numbers are assigned in FIRST-SEEN order, not sorted order --
    /// `enumDirectories` walks the file list and appends. Sorting them would
    /// renumber every file and produce a different archive.
    #[test]
    fn directory_names_are_numbered_in_first_seen_order() {
        let entries = vec![
            entry("zeta/a", 1, false, 0),
            entry("alpha/b", 1, false, 0),
            entry("zeta/c", 1, false, 0),
        ];
        let blocks = vec![ArchiveBlock {
            block_type: BlockType::Data,
            compressor: no_compression(),
            pos: 0,
            orig_size: 3,
            comp_size: 3,
            crc: 0,
            files: Some(3),
        }];
        let body = directory_block(1000, &blocks, &entries);
        let d = directory::read_directory(1000, &body).expect("decodes");
        assert_eq!(d.entries[0].stored_name, "zeta/a");
        assert_eq!(d.entries[1].stored_name, "alpha/b");
        assert_eq!(d.entries[2].stored_name, "zeta/c");
    }

    #[test]
    fn an_empty_archive_still_has_a_readable_footer() {
        let mut w = Writer::new();
        w.write_header();
        w.write_directory(&[], &[]);
        let bytes = w.finish("", "", false);
        let (_, footer) = archive::read_footer(&bytes, &Passwords::default()).expect("footer");
        assert_eq!(footer.blocks.len(), 3);
    }

    #[test]
    fn a_comment_round_trips() {
        let mut w = Writer::new();
        w.write_header();
        w.write_directory(&[], &[]);
        let bytes = w.finish("a comment with Ünïcödé", "", false);
        let (_, footer) = archive::read_footer(&bytes, &Passwords::default()).expect("footer");
        assert_eq!(footer.comment, "a comment with Ünïcödé");
    }

    #[test]
    fn streaming_writer_matches_in_memory_plain_and_with_recovery() {
        let body: Vec<u8> = (0..20_000u32).map(|i| (i.wrapping_mul(17) % 251) as u8).collect();
        let entry = Entry {
            stored_name: "payload.bin".to_string(),
            size: body.len() as u64,
            time: 1_700_000_000,
            is_dir: false,
            crc: crc::calc(&body),
            block: 0,
            pos_in_block: 0,
        };
        let comp = vec!["lz4:b64k".to_string()];

        // Plain archive comparison.
        let mut wm = Writer::new();
        wm.write_header();
        let bm = wm.write_compressed_data(&body, comp.clone(), comp.clone(), 1).expect("mem data");
        wm.write_directory(&[bm], &[entry.clone()]);
        let expected_plain = wm.finish("hi", "", false);

        let plain_path =
            std::env::temp_dir().join(format!("darc-writer-plain-{}.arc", std::process::id()));
        let f = std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(true)
            .open(&plain_path)
            .expect("open temp");
        let mut ws = Writer::with_encryption_to(BufRwFile::new(f), Vec::new(), Vec::new(), Vec::new());
        ws.write_header_stream().expect("hdr");
        let mut r = std::io::Cursor::new(&body);
        let bs = ws
            .write_compressed_stream(&mut r, body.len() as u64, comp.clone(), comp.clone(), 1, 512 * 1024)
            .expect("stream data");
        ws.write_directory_stream(&[bs], &[entry.clone()]).expect("dir");
        drop(ws.finish_stream("hi", "", false).expect("finish"));
        let got_plain = std::fs::read(&plain_path).expect("read back");
        drop(std::fs::remove_file(&plain_path));
        assert_eq!(got_plain, expected_plain);

        // Recovery-record archive comparison.
        let mut wmr = Writer::new();
        wmr.write_header();
        let bmr = wmr.write_compressed_data(&body, comp.clone(), comp.clone(), 1).expect("mem data");
        wmr.write_directory(&[bmr], &[entry.clone()]);
        let expected_rr = wmr
            .finish_with_recovery("rr", "4%", false, 16 * 1024 * 1024)
            .expect("mem rr");

        let rr_path =
            std::env::temp_dir().join(format!("darc-writer-rr-{}.arc", std::process::id()));
        let f2 = std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(true)
            .open(&rr_path)
            .expect("open temp rr");
        let mut wsr = Writer::with_encryption_to(BufRwFile::new(f2), Vec::new(), Vec::new(), Vec::new());
        wsr.write_header_stream().expect("hdr");
        let mut r2 = std::io::Cursor::new(&body);
        let bsr = wsr
            .write_compressed_stream(&mut r2, body.len() as u64, comp.clone(), comp, 1, 512 * 1024)
            .expect("stream data");
        wsr.write_directory_stream(&[bsr], &[entry]).expect("dir");
        drop(
            wsr.finish_stream_with_recovery("rr", "4%", false, 16 * 1024 * 1024)
                .expect("io")
                .expect("rr"),
        );
        let got_rr = std::fs::read(&rr_path).expect("read back rr");
        drop(std::fs::remove_file(&rr_path));
        assert_eq!(got_rr, expected_rr);
    }
}
