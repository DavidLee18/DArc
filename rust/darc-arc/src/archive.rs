//! Opening an archive and reading its directory — `archiveReadInfo`
//! (`ArhiveDirectory.hs:72`).
//!
//! # Where the concurrency is
//!
//! An archive's directory is spread over one or more `DIR_BLOCK`s, each an
//! independently LZMA-compressed unit whose position comes from the footer. They
//! are decoded **in parallel**, and the results concatenated in footer order —
//! so the file list does not depend on which block finished first.
//!
//! That is safe for a reason, not by luck. The Haskell decides solid-block
//! membership in `splitToSolidBlocks`, a pure function
//! (`ArhiveFileList.hs:291`) called before any concurrency exists
//! (`ArcvProcessRead.hs:104`), and measurement backs it: the threaded GHC build
//! is byte-identical to itself across `-N1/-N2/-N8` × `-mt1/-mt8`. Parallelism
//! belongs strictly *below* the partition, never through it.

use crate::block::{self, ArchiveBlock, BlockType, FooterBlock};
use crate::decompress;
use crate::directory::{self, Entry};
use crate::passwords::Passwords;
use rayon::prelude::*;
use std::io::Read;

#[derive(Debug)]
pub enum Error {
    Io(std::io::Error),
    /// `"0357 archive signature not found at the end of archive"`.
    NoSignature,
    /// `"0358 last block of archive is not footer block"`.
    NotAFooter,
    /// `"0359 %1 failed decompression"`, with the block named as
    /// `block_name` names it.
    Block { name: String, cause: decompress::Error },
    /// A service block decoded, but its contents did not parse.
    Malformed { name: String, cause: crate::bytestream::Error },
    /// The block is encrypted and no supplied password opened it. Kept apart
    /// from `Block` because it is not a corruption report: the archive is
    /// intact and the credential is not. `BAD_PASSWORD` in `Errors.hs`.
    BadPassword { name: String },
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::Io(e) => write!(f, "{e}"),
            Error::NoSignature => write!(f, "archive signature not found at the end of archive"),
            Error::NotAFooter => write!(f, "last block of archive is not footer block"),
            Error::Block { name, cause } => write!(f, "{name} failed decompression: {cause}"),
            Error::Malformed { name, cause } => write!(f, "{name} is corrupted: {cause}"),
            Error::BadPassword { name } => write!(f, "{name}: wrong password"),
        }
    }
}

impl std::error::Error for Error {}

impl From<std::io::Error> for Error {
    fn from(e: std::io::Error) -> Self {
        Error::Io(e)
    }
}

/// `ArchiveInfo`.
#[derive(Debug)]
pub struct ArchiveInfo {
    pub footer: FooterBlock,
    /// Every file, in the order the directory blocks list them — which is the
    /// order they occupy the solid blocks.
    pub entries: Vec<Entry>,
    /// The solid blocks, concatenated across directory blocks.
    pub data_blocks: Vec<ArchiveBlock>,
    pub dir_bytes: u64,
    pub dir_cbytes: u64,
    pub data_bytes: u64,
    pub data_cbytes: u64,
}

/// Read the whole file. Kept for `open()` and in-memory callers; archive
/// listing, creation, testing, and extraction read only the needed blocks.
fn read_all(path: &std::path::Path) -> Result<Vec<u8>, Error> {
    let mut f = std::fs::File::open(path)?;
    let size = f.metadata()?.len();
    let mut buf = Vec::with_capacity(usize::try_from(size).unwrap_or(0));
    f.read_to_end(&mut buf)?;
    Ok(buf)
}

fn read_range_from_file(path: &std::path::Path, pos: u64, len: u64, name: String) -> Result<Vec<u8>, Error> {
    use std::io::{Seek, SeekFrom};
    let mut f = std::fs::File::open(path)?;
    let file_len = f.metadata()?.len();
    let want = usize::try_from(len).map_err(|_| Error::Block {
        name: name.clone(),
        cause: decompress::Error::WrongSize { expected: usize::MAX, got: 0 },
    })?;
    let end = match pos.checked_add(len) {
        Some(e) if e <= file_len => e,
        Some(_) | None => {
            return Err(Error::Block {
                name,
                cause: decompress::Error::WrongSize {
                    expected: want,
                    got: usize::try_from(file_len.saturating_sub(pos)).unwrap_or(usize::MAX),
                },
            });
        }
    };
    let _ = end;
    f.seek(SeekFrom::Start(pos))?;
    let mut buf = Vec::new();
    buf.try_reserve_exact(want).map_err(|e| Error::Block {
        name: name.clone(),
        cause: decompress::Error::Io(e.to_string()),
    })?;
    buf.resize(want, 0);
    f.read_exact(&mut buf).map_err(|e| Error::Block {
        name,
        cause: decompress::Error::Io(e.to_string()),
    })?;
    Ok(buf)
}

/// `archiveReadFooter` — find the last descriptor and decode the footer.
pub fn read_footer(data: &[u8], pw: &Passwords) -> Result<(u64, FooterBlock), Error> {
    let size = data.len() as u64;
    let scan = block::SCAN_MAX.min(size);
    let from = (size - scan) as usize;
    let window = data.get(from..).ok_or(Error::NoSignature)?;

    let (_at, descriptor) = block::find_descriptor(from as u64, window, window.len())
        .map_err(|_| Error::NoSignature)?;
    if descriptor.block_type != BlockType::Footer {
        return Err(Error::NotAFooter);
    }
    let body = read_service_block(data, &descriptor, pw)?;
    // Relative to blPos of the footer BLOCK, not of its descriptor.
    let base = descriptor.pos;
    let name = descriptor.name();
    let footer = block::read_footer(base, &body, descriptor)
        .map_err(|cause| Error::Malformed { name, cause })?;
    Ok((base, footer))
}

/// Read only the trailing `SCAN_MAX` bytes and the footer block from `path`.
pub fn read_footer_from_file(
    path: &std::path::Path,
    pw: &Passwords,
) -> Result<(u64, FooterBlock), Error> {
    use std::io::{Seek, SeekFrom};
    let mut f = std::fs::File::open(path)?;
    let size = f.metadata()?.len();
    let scan = block::SCAN_MAX.min(size);
    let from = size - scan;
    let scan_len = usize::try_from(scan).map_err(|_| Error::NoSignature)?;
    let mut window = vec![0u8; scan_len];
    f.seek(SeekFrom::Start(from))?;
    f.read_exact(&mut window)?;

    let (_at, descriptor) = block::find_descriptor(from, &window, window.len())
        .map_err(|_| Error::NoSignature)?;
    if descriptor.block_type != BlockType::Footer {
        return Err(Error::NotAFooter);
    }
    let body = read_service_block_from_file(path, &descriptor, pw)?;
    let base = descriptor.pos;
    let name = descriptor.name();
    let footer = block::read_footer(base, &body, descriptor)
        .map_err(|cause| Error::Malformed { name, cause })?;
    Ok((base, footer))
}

/// `generateDecryption` over a chain read from the archive — give every
/// encryption link the key derived from a password that verifies against its
/// stored check code.
///
/// A chain with no encryption link is returned as-is without touching the KDF,
/// which is what keeps an ordinary archive from paying for PBKDF2 iterations it
/// does not need.
pub fn keyed(compressor: &[String], b: &ArchiveBlock, pw: &Passwords) -> Result<Vec<String>, Error> {
    if !compressor.iter().any(|m| crate::block::is_encryption(m)) {
        return Ok(compressor.to_vec());
    }
    crate::encryption::generate_decryption(compressor, &pw.unpack, &pw.keyfiles).map_err(|e| {
        match e {
            crate::encryption::Error::BadPassword => Error::BadPassword { name: b.name() },
            // Not a password problem: the stored method string is unusable, or
            // the cipher refused what it named. Both are properties of the
            // archive, so they report as a bad block rather than sending the
            // user off to re-type a password that was never wrong.
            // `BadHex` belongs here for exactly the reason above, and is the
            // case that used to arrive as `BadPassword`: a damaged salt decoded
            // short, derived a different key, and failed the check code.
            other @ (crate::encryption::Error::BadMethod(_)
            | crate::encryption::Error::Cipher(_)
            | crate::encryption::Error::BadHex { .. }
            | crate::encryption::Error::NoEntropy
            | crate::encryption::Error::Io(_)) => Error::Block {
                name: b.name(),
                cause: decompress::Error::BadMethod(other.to_string()),
            },
        }
    })
}

/// `archiveBlockReadAll` — the packed bytes of one service block, decompressed
/// and checked.
fn read_service_block(data: &[u8], b: &ArchiveBlock, pw: &Passwords) -> Result<Vec<u8>, Error> {
    let start = b.pos as usize;
    let end = start.saturating_add(b.comp_size as usize);
    let packed = data.get(start..end).ok_or_else(|| Error::Block {
        name: b.name(),
        cause: decompress::Error::WrongSize {
            expected: b.comp_size as usize,
            got: data.len().saturating_sub(start),
        },
    })?;
    let compressor = keyed(&b.compressor, b, pw)?;
    decompress::read_block(&compressor, packed, b.orig_size as usize, b.crc)
        .map_err(|cause| Error::Block { name: b.name(), cause })
}

fn read_service_block_from_file(
    path: &std::path::Path,
    b: &ArchiveBlock,
    pw: &Passwords,
) -> Result<Vec<u8>, Error> {
    let packed = read_range_from_file(path, b.pos, b.comp_size, b.name())?;
    let orig_size = usize::try_from(b.orig_size).map_err(|_| Error::Block {
        name: b.name(),
        cause: decompress::Error::WrongSize { expected: usize::MAX, got: 0 },
    })?;
    let compressor = keyed(&b.compressor, b, pw)?;
    decompress::read_block(&compressor, &packed, orig_size, b.crc)
        .map_err(|cause| Error::Block { name: b.name(), cause })
}

/// `archiveReadInfo` — the footer, then every directory block.
///
/// Reads only the footer descriptor, footer block, and directory blocks from
/// `path`, never the data blocks.
pub fn read_info(path: &std::path::Path, pw: &Passwords) -> Result<ArchiveInfo, Error> {
    let (_base, footer) = read_footer_from_file(path, pw)?;
    read_info_from_file_with(path, footer, pw)
}

/// `read_info`, but with the block list recovered by scanning — `-ba`.
pub fn read_info_broken(path: &std::path::Path, pw: &Passwords) -> Result<ArchiveInfo, Error> {
    let footer = scan_broken_from_file(path)?;
    read_info_from_file_with(path, footer, pw)
}

fn read_info_from_file_with(
    path: &std::path::Path,
    footer: FooterBlock,
    pw: &Passwords,
) -> Result<ArchiveInfo, Error> {
    let dir_blocks: Vec<&ArchiveBlock> =
        footer.blocks.iter().filter(|b| b.block_type == BlockType::Dir).collect();
    let dir_bytes = dir_blocks.iter().map(|b| b.orig_size).sum();
    let dir_cbytes = dir_blocks.iter().map(|b| b.comp_size).sum();
    let decoded: Vec<Result<directory::Directory, Error>> = dir_blocks
        .par_iter()
        .map(|b| {
            let body = read_service_block_from_file(path, b, pw)?;
            directory::read_directory(b.pos, &body)
                .map_err(|cause| Error::Malformed { name: b.name(), cause })
        })
        .collect();
    drop(dir_blocks);
    assemble_archive_info(footer, dir_bytes, dir_cbytes, decoded)
}

/// The half of `read_info` that follows a footer, however that footer was
/// obtained.
pub fn read_info_with(
    data: &[u8],
    footer: FooterBlock,
    pw: &Passwords,
) -> Result<ArchiveInfo, Error> {
    let dir_blocks: Vec<&ArchiveBlock> =
        footer.blocks.iter().filter(|b| b.block_type == BlockType::Dir).collect();
    let dir_bytes = dir_blocks.iter().map(|b| b.orig_size).sum();
    let dir_cbytes = dir_blocks.iter().map(|b| b.comp_size).sum();

    // The parallel step. Each directory block is decompressed and decoded on its
    // own; `collect` into a Vec keeps footer order regardless of completion
    // order, so the file list is identical whatever the scheduler does.
    let decoded: Vec<Result<directory::Directory, Error>> = dir_blocks
        .par_iter()
        .map(|b| {
            let body = read_service_block(data, b, pw)?;
            directory::read_directory(b.pos, &body)
                .map_err(|cause| Error::Malformed { name: b.name(), cause })
        })
        .collect();
    drop(dir_blocks);
    assemble_archive_info(footer, dir_bytes, dir_cbytes, decoded)
}

fn assemble_archive_info(
    footer: FooterBlock,
    dir_bytes: u64,
    dir_cbytes: u64,
    decoded: Vec<Result<directory::Directory, Error>>,
) -> Result<ArchiveInfo, Error> {
    let mut entries = Vec::new();
    let mut data_blocks = Vec::new();
    for d in decoded {
        let d = d?;
        // Entries carry a block index that is local to their own directory
        // block; shift it as the block lists are concatenated.
        let base = data_blocks.len();
        for mut e in d.entries {
            e.block += base;
            entries.push(e);
        }
        data_blocks.extend(d.blocks);
    }

    let data_bytes = data_blocks.iter().map(|b| b.orig_size).sum();
    let data_cbytes = data_blocks.iter().map(|b| b.comp_size).sum();

    Ok(ArchiveInfo {
        footer,
        entries,
        data_blocks,
        dir_bytes,
        dir_cbytes,
        data_bytes,
        data_cbytes,
    })
}

/// Read one file's bytes, by decompressing the solid block that holds it.
///
/// Deliberately naive for now: a solid block is decompressed in full even to
/// extract one file from it, which is what "solid" means — there is no way to
/// start in the middle. Extracting many files from one block should decompress
/// it once, and that is the caller's job to arrange.
pub fn read_entry(
    data: &[u8],
    info: &ArchiveInfo,
    entry: &Entry,
    pw: &Passwords,
) -> Result<Vec<u8>, Error> {
    let b = info.data_blocks.get(entry.block).ok_or(Error::NoSignature)?;
    let start = b.pos as usize;
    let end = start.saturating_add(b.comp_size as usize);
    let packed = data.get(start..end).ok_or_else(|| Error::Block {
        name: b.name(),
        cause: decompress::Error::WrongSize { expected: b.comp_size as usize, got: 0 },
    })?;
    let compressor = keyed(&b.compressor, b, pw)?;
    let unpacked = decompress::decompress_chain(&compressor, packed, b.orig_size as usize)
        .map_err(|cause| Error::Block { name: b.name(), cause })?;
    let from = entry.pos_in_block as usize;
    let to = from.saturating_add(entry.size as usize);
    let bytes = unpacked.get(from..to).ok_or_else(|| Error::Block {
        name: b.name(),
        cause: decompress::Error::WrongSize { expected: to, got: unpacked.len() },
    })?;
    Ok(bytes.to_vec())
}

/// Open the file and hand back its bytes, so a caller can list and then extract
/// without reading it twice.
pub fn open(path: &std::path::Path) -> Result<Vec<u8>, Error> {
    read_all(path)
}

/// `findBlocksInBrokenArchive` (`ArhiveStructure.hs:96`) — recover the block
/// list by SCANNING for descriptors instead of trusting the footer.
///
/// A DArc archive is normally read from its end: the last thing in the file is
/// the FOOTER block, which lists every other block. Lose it — a truncated
/// download, a bad sector — and nothing is readable even when every data block
/// survives. `-ba` walks the file instead, collecting the descriptor each block
/// carries, and fabricates a footer from what it finds.
///
/// Backwards in `HUGE_BUFFER_SIZE` windows, because `find_descriptor` searches
/// DOWNWARD from the end of what it is handed, so each call returns the highest
/// descriptor below the previous one.
///
/// The fabricated footer cannot know what only the real one recorded: no
/// comment, no recovery info, not locked, and an SFX size taken from the
/// earliest block (`:113`).
pub fn scan_broken(data: &[u8]) -> Result<FooterBlock, Error> {
    // Every offset carrying the descriptor signature, in file order. A
    // signature can also occur by chance inside compressed data; the CRC below
    // is what separates the two, exactly as it does for the footer.
    let sig = block::SIGNATURE.to_le_bytes();
    let candidates: Vec<usize> = (0..data.len().saturating_sub(4))
        .filter(|i| data[*i..*i + 4] == sig)
        .collect();

    // `read_descriptor` takes the CRC from the LAST FOUR BYTES of the window it
    // is handed, so the window has to end exactly where the descriptor ends.
    // For the footer that is EOF, which is why the normal read can pass a
    // window straight to it -- but nothing tells a scan where any other
    // descriptor stops. So each candidate end is tried in turn and the CRC
    // decides. `aSCAN_MAX` is the bound: a descriptor is certainly shorter
    // (ArhiveStructure.hs:100 sizes its buffer on exactly that assumption).
    let mut blocks: Vec<ArchiveBlock> = Vec::new();
    for p in candidates {
        let limit = (p + block::SCAN_MAX as usize).min(data.len());
        for end in (p + 8)..=limit {
            match block::read_descriptor(p as u64, &data[p..end]) {
                Ok(b) => {
                    blocks.push(b);
                    break;
                }
                Err(_) => {}
            }
        }
    }
    if blocks.is_empty() {
        // `"0356 archive directory not found"`.
        return Err(Error::NoSignature);
    }
    blocks.reverse();
    let sfx_size = blocks.iter().map(|b| b.pos).min().unwrap_or(0);
    // No autorun either, for the same reason there is no comment: only the real
    // footer recorded it, and this one is fabricated. An SFX whose footer is
    // gone therefore extracts and runs nothing, which is the safe direction.
    Ok(FooterBlock {
        blocks,
        locked: false,
        comment: String::new(),
        recovery: String::new(),
        sfx_size,
        autorun: String::new(),
    })
}

/// Windowed counterpart to [`scan_broken`] so `-ba` never reads a large
/// archive wholly into memory.
pub fn scan_broken_from_file(path: &std::path::Path) -> Result<FooterBlock, Error> {
    use std::io::{Seek, SeekFrom};
    let mut f = std::fs::File::open(path)?;
    let file_len = f.metadata()?.len();
    let sig = block::SIGNATURE.to_le_bytes();
    let window_size: u64 = 1024 * 1024;
    let overlap: u64 = block::SCAN_MAX;
    let mut buf = Vec::new();
    let mut seen: std::collections::HashSet<u64> = std::collections::HashSet::new();
    let mut blocks: Vec<ArchiveBlock> = Vec::new();

    let mut offset = 0u64;
    while offset < file_len {
        let len = (window_size + overlap).min(file_len - offset) as usize;
        buf.resize(len, 0);
        f.seek(SeekFrom::Start(offset))?;
        f.read_exact(&mut buf)?;
        let search_end = window_size.min(file_len - offset) as usize;
        let scan_limit = search_end.min(buf.len().saturating_sub(4));
        for rel in 0..scan_limit {
            if buf[rel..rel + 4] != sig {
                continue;
            }
            let abs_pos = offset + rel as u64;
            if !seen.insert(abs_pos) {
                continue;
            }
            let max_end = (rel + block::SCAN_MAX as usize).min(buf.len());
            for end in (rel + 8)..=max_end {
                if let Ok(b) = block::read_descriptor(abs_pos, &buf[rel..end]) {
                    blocks.push(b);
                    break;
                }
            }
        }
        offset = offset.saturating_add(window_size);
    }

    if blocks.is_empty() {
        return Err(Error::NoSignature);
    }
    blocks.reverse();
    let sfx_size = blocks.iter().map(|b| b.pos).min().unwrap_or(0);
    Ok(FooterBlock {
        blocks,
        locked: false,
        comment: String::new(),
        recovery: String::new(),
        sfx_size,
        autorun: String::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::directory::Entry;
    use crate::writer::{no_compression, Writer};

    #[test]
    fn read_info_and_broken_from_file_match_in_memory() {
        let mut w = Writer::new();
        w.write_header();
        let body = b"hello streaming archive world";
        let b = w.write_data(body, no_compression(), 1).expect("writes data");
        let entries = vec![Entry {
            stored_name: "a.txt".to_string(),
            size: body.len() as u64,
            time: 123,
            is_dir: false,
            crc: crate::crc::calc(body),
            block: 0,
            pos_in_block: 0,
        }];
        w.write_directory(&[b], &entries);
        let bytes = w.finish("cmt", "", false);

        let path = std::env::temp_dir().join(format!("darc-arch-test-{}.arc", std::process::id()));
        std::fs::write(&path, &bytes).expect("writes temp");
        let pw = Passwords::default();

        let (_, mem_footer) = read_footer(&bytes, &pw).expect("mem footer");
        let mem_info = read_info_with(&bytes, mem_footer.clone(), &pw).expect("mem info");
        let file_info = read_info(&path, &pw).expect("file info");
        assert_eq!(file_info.footer.blocks, mem_info.footer.blocks);
        assert_eq!(file_info.footer.comment, mem_info.footer.comment);
        assert_eq!(file_info.entries, mem_info.entries);
        assert_eq!(file_info.data_blocks, mem_info.data_blocks);

        let mem_broken = scan_broken(&bytes).expect("mem broken");
        let file_broken = scan_broken_from_file(&path).expect("file broken");
        assert_eq!(file_broken.blocks, mem_broken.blocks);

        let broken_info = read_info_broken(&path, &pw).expect("broken info");
        assert_eq!(broken_info.entries, mem_info.entries);

        drop(std::fs::remove_file(&path));
    }
}
