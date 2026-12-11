//! Bounded-memory (external) sort of lines.
//!
//! Lines are pushed one at a time into a [`Sorter`], which keeps them in memory up to a byte
//! budget; past that, each full batch is sorted and spilled to a temporary file (a "run"), and the
//! runs are k-way merged at the end (in several passes if there are many). When everything fits in
//! one batch, which is the common case, no temporary file is written.
//!
//! The sort is *stable* and orders lines by a key: a prefix of the line, whose length is given by
//! a `key_len` function (the whole line, or e.g. the line up to its first TAB). Lines with equal
//! keys come out in the order they were pushed.
//!
//! Used to sort minimap2's SAM output (`crate::minimap2`) and, when the inputs are not already
//! sorted, the count tables merged by `collect()` (`crate::paste`).

use std::cmp::Ordering;
use std::collections::BinaryHeap;
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};
use std::path::PathBuf;

use crate::tempfiles::TempFiles;

/// Line bytes sorted in memory at a time; beyond this, sorted runs are spilled to disk.
pub const DEFAULT_CHUNK_BYTES: usize = 256 << 20;

/// The most runs merged at once (each holds an open file); with more, the runs are first merged in
/// groups of this size.
pub const DEFAULT_MAX_FANIN: usize = 128;

/// The length of a line's sort key (a prefix of the line).
pub type KeyLen = fn(&[u8]) -> usize;

/// The whole line is the key: a plain bytewise sort.
pub fn whole_line(line: &[u8]) -> usize {
    line.len()
}

/// The key is the line up to (not including) its first TAB, or the whole line if it has none.
pub fn up_to_tab(line: &[u8]) -> usize {
    memchr::memchr(b'\t', line).unwrap_or(line.len())
}

/// Read the next line into `line` (cleared first), without its `\n`. Returns `false` at EOF.
pub fn read_line<R: BufRead>(reader: &mut R, line: &mut Vec<u8>) -> std::io::Result<bool> {
    line.clear();
    if reader.read_until(b'\n', line)? == 0 {
        return Ok(false);
    }
    if line.last() == Some(&b'\n') {
        line.pop();
    }
    Ok(true)
}

/// An external sorter: [`push`](Sorter::push) the lines (without their `\n`, and not containing
/// one), then [`finish`](Sorter::finish) writes them, sorted, each followed by `\n`.
pub struct Sorter<'a> {
    temp: &'a TempFiles,
    /// Prefix of the temporary run files' names.
    prefix: &'static str,
    key_len: KeyLen,
    chunk_bytes: usize,
    max_fanin: usize,
    chunk: LineChunk,
    runs: Vec<PathBuf>,
}

impl<'a> Sorter<'a> {
    pub fn new(temp: &'a TempFiles, prefix: &'static str, key_len: KeyLen) -> Self {
        Sorter::with_limits(
            temp,
            prefix,
            key_len,
            DEFAULT_CHUNK_BYTES,
            DEFAULT_MAX_FANIN,
        )
    }

    /// Like [`new`](Sorter::new), with explicit memory and fan-in limits (for tests).
    pub fn with_limits(
        temp: &'a TempFiles,
        prefix: &'static str,
        key_len: KeyLen,
        chunk_bytes: usize,
        max_fanin: usize,
    ) -> Self {
        Sorter {
            temp,
            prefix,
            key_len,
            chunk_bytes,
            max_fanin: max_fanin.max(2),
            chunk: LineChunk::default(),
            runs: Vec::new(),
        }
    }

    pub fn push(&mut self, line: &[u8]) -> std::io::Result<()> {
        self.chunk.push(line);
        if self.chunk.data.len() >= self.chunk_bytes {
            let run = self.write_run()?;
            self.runs.push(run);
        }
        Ok(())
    }

    /// Write all the lines, sorted, to `out`, and remove the temporary files.
    pub fn finish<W: Write>(mut self, out: &mut W) -> std::io::Result<()> {
        if self.runs.is_empty() {
            self.chunk.sort(self.key_len);
            return self.chunk.write_to(out);
        }
        if !self.chunk.lines.is_empty() {
            let run = self.write_run()?;
            self.runs.push(run);
        }
        self.chunk = LineChunk::default();
        let mut runs = std::mem::take(&mut self.runs);
        while runs.len() > self.max_fanin {
            let mut merged = Vec::with_capacity(runs.len().div_ceil(self.max_fanin));
            for group in runs.chunks(self.max_fanin) {
                let path = self.new_run_path()?;
                let mut w = BufWriter::new(File::create(&path)?);
                merge_runs(group, self.key_len, &mut w)?;
                w.flush()?;
                for r in group {
                    self.temp.remove_if_temporary(r);
                }
                merged.push(path);
            }
            runs = merged;
        }
        merge_runs(&runs, self.key_len, out)?;
        for r in &runs {
            self.temp.remove_if_temporary(r);
        }
        Ok(())
    }

    fn new_run_path(&self) -> std::io::Result<PathBuf> {
        self.temp
            .new_file(self.prefix, "txt")
            .map_err(|e| std::io::Error::other(e.to_string()))
    }

    /// Sort the current batch, write it to a new run file, and empty it (keeping its allocations).
    fn write_run(&mut self) -> std::io::Result<PathBuf> {
        let path = self.new_run_path()?;
        self.chunk.sort(self.key_len);
        let mut w = BufWriter::with_capacity(1 << 20, File::create(&path)?);
        self.chunk.write_to(&mut w)?;
        w.flush()?;
        self.chunk.data.clear();
        self.chunk.lines.clear();
        Ok(path)
    }
}

impl Drop for Sorter<'_> {
    /// On an early return (an error), remove the runs now rather than at the end of the run.
    fn drop(&mut self) {
        for r in &self.runs {
            self.temp.remove_if_temporary(r);
        }
    }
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

    /// Stable sort by key.
    fn sort(&mut self, key_len: KeyLen) {
        let data = &self.data;
        let key = |&(s, e): &(usize, usize)| {
            let line = &data[s..e];
            &line[..key_len(line)]
        };
        self.lines.sort_by(|a, b| key(a).cmp(key(b)));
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

/// A line waiting in the merge heap, from run `run`. Ordered so that the max-heap pops the
/// smallest key first and, among equal keys, the earliest run (which keeps the merge stable).
struct HeapItem {
    line: Vec<u8>,
    key_len: usize,
    run: usize,
}

impl HeapItem {
    fn key(&self) -> &[u8] {
        &self.line[..self.key_len]
    }
}

impl Ord for HeapItem {
    fn cmp(&self, other: &Self) -> Ordering {
        (other.key(), other.run).cmp(&(self.key(), self.run))
    }
}

impl PartialOrd for HeapItem {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl PartialEq for HeapItem {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == Ordering::Equal
    }
}

impl Eq for HeapItem {}

/// Stable k-way merge of sorted run files (`\n`-terminated lines) into `out`.
fn merge_runs<W: Write>(runs: &[PathBuf], key_len: KeyLen, out: &mut W) -> std::io::Result<()> {
    let mut readers = Vec::with_capacity(runs.len());
    let mut heap = BinaryHeap::with_capacity(runs.len());
    for (run, path) in runs.iter().enumerate() {
        let mut r = BufReader::with_capacity(256 << 10, File::open(path)?);
        let mut line = Vec::new();
        if read_line(&mut r, &mut line)? {
            let key_len = key_len(&line);
            heap.push(HeapItem { line, key_len, run });
        }
        readers.push(r);
    }
    while let Some(mut item) = heap.pop() {
        out.write_all(&item.line)?;
        out.write_all(b"\n")?;
        if read_line(&mut readers[item.run], &mut item.line)? {
            item.key_len = key_len(&item.line);
            heap.push(item);
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Sort `lines` with the given limits (in a fresh temp dir); return the output and the number
    /// of files left in the temp dir.
    fn sort_with(
        lines: &[&[u8]],
        key_len: KeyLen,
        chunk_bytes: usize,
        fanin: usize,
    ) -> (Vec<u8>, usize) {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let dir = std::env::temp_dir().join(format!(
            "ngless-extsort-test-{}-{}",
            std::process::id(),
            N.fetch_add(1, Ordering::Relaxed)
        ));
        let temp = TempFiles::new(&dir, false);
        let mut s = Sorter::with_limits(&temp, "run.", key_len, chunk_bytes, fanin);
        for l in lines {
            s.push(l).unwrap();
        }
        let mut out = Vec::new();
        s.finish(&mut out).unwrap();
        let left = std::fs::read_dir(&dir).unwrap().count();
        drop(temp);
        let _ = std::fs::remove_dir_all(&dir);
        (out, left)
    }

    #[test]
    fn sorts_bytewise_in_memory_and_spilled() {
        let mut x: u64 = 12345;
        let lines: Vec<Vec<u8>> = (0..2000)
            .map(|_| {
                x = x
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                // Duplicates and lines that are prefixes of others.
                format!("r{}\t{}", (x >> 33) % 500, (x >> 20) % 3).into_bytes()
            })
            .collect();
        let refs: Vec<&[u8]> = lines.iter().map(|l| l.as_slice()).collect();
        let mut expected = lines.clone();
        expected.sort();
        let expected: Vec<u8> = expected
            .iter()
            .flat_map(|l| [&l[..], b"\n"].concat())
            .collect();
        for (chunk, fanin) in [(1 << 20, 100), (500, 1000), (500, 3), (1, 2)] {
            let (out, left) = sort_with(&refs, whole_line, chunk, fanin);
            assert!(out == expected, "chunk {chunk}, fan-in {fanin}");
            assert_eq!(left, 0, "temporary files left behind");
        }
    }

    #[test]
    fn key_sort_is_stable() {
        // Equal keys keep their input order, in memory and across runs.
        let lines: Vec<Vec<u8>> = (0..300)
            .map(|i| format!("k{}\t{i}", (i * 7) % 10).into_bytes())
            .collect();
        let refs: Vec<&[u8]> = lines.iter().map(|l| l.as_slice()).collect();
        let mut expected = lines.clone();
        expected.sort_by(|a, b| a[..up_to_tab(a)].cmp(&b[..up_to_tab(b)]));
        let expected: Vec<u8> = expected
            .iter()
            .flat_map(|l| [&l[..], b"\n"].concat())
            .collect();
        for (chunk, fanin) in [(1 << 20, 100), (50, 1000), (50, 2)] {
            let (out, left) = sort_with(&refs, up_to_tab, chunk, fanin);
            assert!(out == expected, "chunk {chunk}, fan-in {fanin}");
            assert_eq!(left, 0);
        }
    }

    #[test]
    fn empty_input() {
        assert_eq!(sort_with(&[], whole_line, 10, 2), (Vec::new(), 0));
        assert_eq!(sort_with(&[b""], whole_line, 10, 2).0, b"\n".to_vec());
    }
}
