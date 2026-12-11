//! Thin wrapper around the external `minimap2` binary, mirroring
//! `NGLess/StandardModules/Mappers/Minimap2.hs` and the minimap2 arm of
//! `NGLess/Interpretation/Map.hs`.
//!
//! Like the bwa wrapper (`crate::mapper`), NGLess shells out to `minimap2` to build a reference
//! index and to map reads. The binary is taken from `$NGLESS_MINIMAP2_BIN` or `minimap2` on
//! `PATH`. The version is queried at runtime and embedded in the index file name so that indices
//! built with one minimap2 do not get reused by another (mirrors `indexName`, which uses the
//! compile-time `minimap2Version`; the Rust build queries the actual binary, matching how
//! `crate::mapper` handles the bwa version).
//!
//! Two things differ from the bwa path and are faithful to the Haskell module:
//!   * mapping is done against the raw FASTA (`refIndex` in `callMapper`), not against the
//!     pre-built `.mm2.idx`; the index existence check only gates index *creation*.
//!   * minimap2's SAM output is *sorted* (header lines kept in order, then the alignment lines
//!     sorted bytewise-ascending) before being written, mirroring `sortSam`. The sort is done in
//!     bounded memory, spilling sorted runs to temporary files when the output is large (see
//!     [`sort_sam_file`]).

use std::cmp::Reverse;
use std::collections::BinaryHeap;
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::OnceLock;

use crate::errors::{NgError, NgErrorType, NgResult};
use crate::tempfiles::TempFiles;

/// Alignment-line bytes sorted in memory at a time; larger outputs are sorted in runs of this
/// size, spilled to temporary files and merged.
const SORT_CHUNK_BYTES: usize = 256 << 20;

/// The most sorted runs merged at once (each holds an open file); with more, the runs are first
/// merged in groups of this size.
const MAX_MERGE_FANIN: usize = 128;

/// The minimap2 binary to invoke.
pub fn minimap2_bin() -> String {
    std::env::var("NGLESS_MINIMAP2_BIN").unwrap_or_else(|_| "minimap2".to_string())
}

/// The minimap2 version string used in index names (e.g. `2.31`), cached after the first query.
///
/// `minimap2 --version` prints a single line like `2.31-r1302`; we take the token before the
/// first `-` (matching the bundled `minimap2Version` constant, which omits the `-r...` suffix).
pub fn minimap2_version() -> NgResult<&'static str> {
    static VERSION: OnceLock<String> = OnceLock::new();
    if let Some(v) = VERSION.get() {
        return Ok(v.as_str());
    }
    let out = Command::new(minimap2_bin())
        .arg("--version")
        .output()
        .map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not run minimap2 (to determine its version): {e}"),
            )
        })?;
    let banner = String::from_utf8_lossy(&out.stdout);
    let version = banner
        .lines()
        .next()
        .map(|v| v.trim().split('-').next().unwrap_or("").trim().to_string())
        .filter(|v| !v.is_empty())
        .ok_or_else(|| {
            NgError::new(
                NgErrorType::SystemError,
                "Could not determine minimap2 version from its output.".to_string(),
            )
        })?;
    let _ = VERSION.set(version);
    Ok(VERSION.get().unwrap().as_str())
}

/// The index file for `fafile` (mirrors `indexName`): `<base>-minimap2-<version><ext>.mm2.idx`,
/// e.g. `ref.fna` with minimap2 2.31 becomes `ref-minimap2-2.31.fna.mm2.idx`.
pub fn index_name(fafile: &str) -> NgResult<String> {
    let version = minimap2_version()?;
    Ok(format!(
        "{}.mm2.idx",
        split_extension(fafile, &format!("-minimap2-{version}"))
    ))
}

/// Insert `insert` between the base name and the extension of `path` (mirrors Haskell's
/// `splitExtension` + concatenation). `ref.fna` + `-minimap2-X` -> `ref-minimap2-X.fna`.
fn split_extension(path: &str, insert: &str) -> String {
    match path.rfind('.') {
        Some(dot) if dot > path.rfind('/').map(|s| s + 1).unwrap_or(0) => {
            format!("{}{}{}", &path[..dot], insert, &path[dot..])
        }
        _ => format!("{path}{insert}"),
    }
}

/// Whether a minimap2 index already exists for `fafile` (mirrors `hasValidIndex`).
pub fn has_valid_index(fafile: &str) -> NgResult<bool> {
    Ok(Path::new(&index_name(fafile)?).exists())
}

/// Build a minimap2 index for `fafile` (mirrors `createIndex`): `minimap2 <fafile> -d <index>`.
pub fn create_index(fafile: &str) -> NgResult<()> {
    let index = index_name(fafile)?;
    let out = Command::new(minimap2_bin())
        .arg(fafile)
        .arg("-d")
        .arg(&index)
        .output()
        .map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not run minimap2 (index): {e}"),
            )
        })?;
    if !out.status.success() {
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!(
                "Failed minimap2 index (exit {:?}).\nError message was:\n{}",
                out.status.code(),
                String::from_utf8_lossy(&out.stderr)
            ),
        ));
    }
    Ok(())
}

/// Map an interleaved FASTQ stream against `ref_fasta` with `minimap2 -a`, writing the *sorted*
/// SAM output to `out_sam` (mirrors `callMapper` + `sortSam`). `-a` requests SAM output; the
/// reference is the raw FASTA (not the `.mm2.idx`), matching the Haskell module.
///
/// The reads are streamed to minimap2, whose output goes to a temporary file in `temp`; that is
/// then sorted into `out_sam` with [`sort_sam_file`].
pub fn call_mapper(
    ref_fasta: &str,
    rs: &crate::fastq::ReadSet,
    extra_args: &[String],
    out_sam: &Path,
    temp: &TempFiles,
) -> NgResult<()> {
    let threads = crate::parallel::external_tool_threads();
    let mut cmd = Command::new(minimap2_bin());
    cmd.arg("-t")
        .arg(threads.to_string())
        .arg("-a")
        .args(extra_args)
        .arg(ref_fasta)
        .arg("-");
    let unsorted = temp.new_file("minimap2_unsorted.", "sam")?;
    let mapped = crate::mapper::run_mapper_process(cmd, "minimap2", rs, &unsorted, None)
        .and_then(|()| sort_sam_file(&unsorted, out_sam, temp));
    temp.remove_if_temporary(&unsorted);
    mapped
}

/// Sort the SAM file `input` into `output` the way `sortSam` does: keep the leading `@`-header
/// lines in their original order, then sort the remaining (alignment) lines bytewise-ascending.
/// Lines are split on `\n` and every output line ends with one.
///
/// Memory is bounded by [`SORT_CHUNK_BYTES`]: when the alignment lines do not fit, sorted runs are
/// spilled to temporary files in `temp` and merged. `input` is removed (if it is a temporary file
/// of `temp`) as soon as it has been read, so that it and the runs are not on disk at the same
/// time.
pub fn sort_sam_file(input: &Path, output: &Path, temp: &TempFiles) -> NgResult<()> {
    sort_sam_file_with(input, output, temp, SORT_CHUNK_BYTES, MAX_MERGE_FANIN)
}

fn sort_sam_file_with(
    input: &Path,
    output: &Path,
    temp: &TempFiles,
    chunk_bytes: usize,
    max_fanin: usize,
) -> NgResult<()> {
    let io_err = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not sort mapping output {}: {e}", input.display()),
        )
    };
    let mut reader = BufReader::with_capacity(1 << 20, File::open(input).map_err(io_err)?);
    let mut out = BufWriter::with_capacity(1 << 20, File::create(output).map_err(io_err)?);

    // The header is the leading run of lines starting with `@`; it is written as is.
    let mut line = Vec::new();
    let mut chunk = LineChunk::default();
    while read_line(&mut reader, &mut line).map_err(io_err)? {
        if line.first() == Some(&b'@') {
            out.write_all(&line).map_err(io_err)?;
            out.write_all(b"\n").map_err(io_err)?;
        } else {
            chunk.push(&line);
            break;
        }
    }
    let mut runs: Vec<PathBuf> = Vec::new();
    while read_line(&mut reader, &mut line).map_err(io_err)? {
        chunk.push(&line);
        if chunk.data.len() >= chunk_bytes {
            runs.push(write_run(&mut chunk, temp).map_err(io_err)?);
        }
    }
    drop(reader);
    temp.remove_if_temporary(input);

    if runs.is_empty() {
        // Everything fitted in memory (the common case): no temporary files.
        chunk.sort();
        chunk.write_to(&mut out).map_err(io_err)?;
    } else {
        if !chunk.lines.is_empty() {
            runs.push(write_run(&mut chunk, temp).map_err(io_err)?);
        }
        drop(chunk);
        while runs.len() > max_fanin {
            let mut merged = Vec::with_capacity(runs.len().div_ceil(max_fanin));
            for group in runs.chunks(max_fanin) {
                let path = temp.new_file("minimap2_sort_run.", "sam")?;
                let mut w = BufWriter::new(File::create(&path).map_err(io_err)?);
                merge_runs(group, &mut w).map_err(io_err)?;
                w.flush().map_err(io_err)?;
                for r in group {
                    temp.remove_if_temporary(r);
                }
                merged.push(path);
            }
            runs = merged;
        }
        merge_runs(&runs, &mut out).map_err(io_err)?;
        for r in &runs {
            temp.remove_if_temporary(r);
        }
    }
    out.flush().map_err(io_err)
}

/// Read the next line into `line` (cleared first), without its `\n`. Returns `false` at EOF.
fn read_line<R: BufRead>(reader: &mut R, line: &mut Vec<u8>) -> std::io::Result<bool> {
    line.clear();
    if reader.read_until(b'\n', line)? == 0 {
        return Ok(false);
    }
    if line.last() == Some(&b'\n') {
        line.pop();
    }
    Ok(true)
}

/// A batch of lines stored contiguously (one allocation, rather than one per line).
#[derive(Default)]
struct LineChunk {
    data: Vec<u8>,
    /// `(start, end)` of each line in `data`.
    lines: Vec<(usize, usize)>,
}

impl LineChunk {
    fn push(&mut self, line: &[u8]) {
        let start = self.data.len();
        self.data.extend_from_slice(line);
        self.lines.push((start, self.data.len()));
    }

    fn sort(&mut self) {
        let data = &self.data;
        self.lines
            .sort_unstable_by(|a, b| data[a.0..a.1].cmp(&data[b.0..b.1]));
    }

    /// Write the lines, each followed by `\n`, in their current order.
    fn write_to<W: Write>(&self, out: &mut W) -> std::io::Result<()> {
        for &(start, end) in &self.lines {
            out.write_all(&self.data[start..end])?;
            out.write_all(b"\n")?;
        }
        Ok(())
    }
}

/// Sort `chunk`, write it to a new temporary file, and empty it (keeping its allocations).
fn write_run(chunk: &mut LineChunk, temp: &TempFiles) -> std::io::Result<PathBuf> {
    let path = temp
        .new_file("minimap2_sort_run.", "sam")
        .map_err(|e| std::io::Error::other(e.to_string()))?;
    chunk.sort();
    let mut w = BufWriter::with_capacity(1 << 20, File::create(&path)?);
    chunk.write_to(&mut w)?;
    w.flush()?;
    chunk.data.clear();
    chunk.lines.clear();
    Ok(path)
}

/// K-way merge of sorted run files (one line per `\n`-terminated line) into `out`.
fn merge_runs<W: Write>(runs: &[PathBuf], out: &mut W) -> std::io::Result<()> {
    let mut readers = Vec::with_capacity(runs.len());
    // Min-heap of (next line, index of the run it came from).
    let mut heap = BinaryHeap::with_capacity(runs.len());
    for (i, path) in runs.iter().enumerate() {
        let mut r = BufReader::with_capacity(256 << 10, File::open(path)?);
        let mut line = Vec::new();
        if read_line(&mut r, &mut line)? {
            heap.push(Reverse((line, i)));
        }
        readers.push(r);
    }
    while let Some(Reverse((mut line, i))) = heap.pop() {
        out.write_all(&line)?;
        out.write_all(b"\n")?;
        if read_line(&mut readers[i], &mut line)? {
            heap.push(Reverse((line, i)));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn split_extension_inserts_before_ext() {
        assert_eq!(
            split_extension("ref.fna", "-minimap2-2.31"),
            "ref-minimap2-2.31.fna"
        );
        assert_eq!(
            split_extension("ref", "-minimap2-2.31"),
            "ref-minimap2-2.31"
        );
        assert_eq!(split_extension("a.b/ref", "-X"), "a.b/ref-X");
    }

    /// Sort `input` with [`sort_sam_file_with`] (in a fresh temp dir) and return the output and
    /// the number of files left in the temp dir afterwards.
    fn sort_with(input: &[u8], chunk_bytes: usize, max_fanin: usize) -> (Vec<u8>, usize) {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let dir = std::env::temp_dir().join(format!(
            "ngless-mm2-sort-test-{}-{}",
            std::process::id(),
            N.fetch_add(1, Ordering::Relaxed)
        ));
        let temp = TempFiles::new(&dir, false);
        let inp = temp.new_file("in.", "sam").unwrap();
        std::fs::write(&inp, input).unwrap();
        let outp = dir.join("out.sam");
        sort_sam_file_with(&inp, &outp, &temp, chunk_bytes, max_fanin).unwrap();
        let out = std::fs::read(&outp).unwrap();
        std::fs::remove_file(&outp).unwrap();
        let left = std::fs::read_dir(&dir).unwrap().count();
        drop(temp);
        let _ = std::fs::remove_dir_all(&dir);
        (out, left)
    }

    fn sort(input: &[u8]) -> Vec<u8> {
        sort_with(input, SORT_CHUNK_BYTES, MAX_MERGE_FANIN).0
    }

    #[test]
    fn sort_sam_keeps_headers_then_sorts_body() {
        let input = b"@HD\tVN:1.6\n@SQ\tSN:ref\nr2\t0\tref\nr1\t0\tref\nr3\t0\tref\n";
        assert_eq!(
            sort(input),
            b"@HD\tVN:1.6\n@SQ\tSN:ref\nr1\t0\tref\nr2\t0\tref\nr3\t0\tref\n".to_vec()
        );
    }

    #[test]
    fn sort_sam_handles_missing_trailing_newline() {
        assert_eq!(
            sort(b"@HD\tx\nb\ta\na\tb"),
            b"@HD\tx\na\tb\nb\ta\n".to_vec()
        );
    }

    #[test]
    fn sort_sam_edge_cases() {
        assert_eq!(sort(b""), b"".to_vec());
        assert_eq!(sort(b"@HD\n@SQ"), b"@HD\n@SQ\n".to_vec());
        // Only the *leading* `@` lines are the header; an empty line is an alignment line.
        assert_eq!(sort(b"@HD\nb\n@x\n\na\n"), b"@HD\n\n@x\na\nb\n".to_vec());
    }

    #[test]
    fn sort_sam_spills_and_merges_to_the_same_result() {
        // Pseudo-random alignment lines, with duplicates and lines that are prefixes of others.
        let mut input = b"@HD\tVN:1.6\n@SQ\tSN:ref\tLN:100\n".to_vec();
        let mut x: u64 = 12345;
        for _ in 0..2000 {
            x = x
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let name = (x >> 33) % 500;
            input.extend_from_slice(format!("r{name}\t{}\tref\n", (x >> 20) % 3).as_bytes());
        }
        let (in_memory, left) = sort_with(&input, SORT_CHUNK_BYTES, MAX_MERGE_FANIN);
        assert_eq!(left, 0);
        // Small chunks: many runs, merged in one pass; then several passes (fan-in 3).
        for (chunk_bytes, max_fanin) in [(500, 1000), (500, 3), (1, 2)] {
            let (spilled, left) = sort_with(&input, chunk_bytes, max_fanin);
            assert!(
                spilled == in_memory,
                "chunk {chunk_bytes}, fan-in {max_fanin}"
            );
            assert_eq!(left, 0, "temporary files left behind");
        }
        // And the body is sorted, after the header.
        let text = String::from_utf8(in_memory).unwrap();
        let body: Vec<&str> = text.lines().skip(2).collect();
        assert!(body.windows(2).all(|w| w[0] <= w[1]));
        assert_eq!(body.len(), 2000);
    }
}
