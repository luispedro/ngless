//! Merging count tables into one (mirrors `pasteCounts`): the engine of `collect()` and of the
//! internal `__paste` test function.
//!
//! Each input is a TSV table: a header line, then rows `index<TAB>values...`. The output has one
//! row per index found in *any* input, in ascending (bytewise) index order, with each input's
//! value columns (all zeros for an input that lacks the row). If an index appears more than once
//! in an input, its last row is used.
//!
//! This is done while streaming, as a merge-join over inputs sorted by index, so memory does not
//! grow with the number or size of the tables. `count()` usually writes its rows sorted already;
//! the inputs are checked as they are read and, if any is not sorted (or has a repeated index),
//! all are first sorted into temporary files (with [`crate::extsort`]) and the merge is redone.
//! At most [`MAX_OPEN_INPUTS`] inputs are open at once: with more, they are merged in groups into
//! intermediate tables, which are then merged.

use std::io::{BufRead, Write};

use crate::compression::{self, StreamWriter};
use crate::errors::{NgError, NgErrorType, NgResult};
use crate::extsort::{self, read_line, Sorter};
use crate::tempfiles::TempFiles;

/// The most inputs open (and merged) at once; kept well under the usual limit of 1024 open files.
const MAX_OPEN_INPUTS: usize = 256;

/// Merge the count tables `inputs` into `ofile` (compressed by extension), with a `# <comment>`
/// line for each of `comments`, then the header line (`\t` + `headers`), then the merged rows. The
/// write is atomic (temporary sibling + rename); with `durable`, the file is also `fsync`ed before
/// the rename (as `collect()` needs, since concurrent runs may race to write it).
pub fn paste_counts(
    ofile: &str,
    durable: bool,
    comments: &[String],
    headers: &[String],
    inputs: &[String],
    temp: &TempFiles,
) -> NgResult<()> {
    paste_counts_with(
        ofile,
        durable,
        comments,
        headers,
        inputs,
        temp,
        MAX_OPEN_INPUTS,
    )
}

fn paste_counts_with(
    ofile: &str,
    durable: bool,
    comments: &[String],
    headers: &[String],
    inputs: &[String],
    temp: &TempFiles,
    max_open: usize,
) -> NgResult<()> {
    let raw: Vec<Table> = inputs
        .iter()
        .map(|p| Table {
            path: p.clone(),
            kind: TableKind::Raw,
        })
        .collect();
    // Optimistically merge the inputs as they are. That is not possible when writing straight to a
    // device (e.g. /dev/stdout): a retry would repeat what was already written.
    if compression::is_renameable_dest(ofile) {
        match write_table(ofile, durable, comments, headers, &raw, temp, max_open) {
            Err(PasteError::Unsorted) => {}
            r => return r.map_err(PasteError::into_ng),
        }
    }
    let mut sorted = Vec::with_capacity(raw.len());
    let result = (|| {
        for t in &raw {
            sorted.push(sort_table(&t.path, temp)?);
        }
        write_table(ofile, durable, comments, headers, &sorted, temp, max_open)
            .map_err(PasteError::into_ng)
    })();
    for t in &sorted {
        temp.remove_if_temporary(std::path::Path::new(&t.path));
    }
    result
}

/// An input table of the merge.
struct Table {
    path: String,
    kind: TableKind,
}

enum TableKind {
    /// An input file: a header line (whose TAB count gives the number of value columns), then rows
    /// that are checked to be strictly increasing by index.
    Raw,
    /// A headerless intermediate table: rows sorted by index, possibly repeated (the last one
    /// wins), with `ncols` value columns.
    Sorted { ncols: usize },
}

enum PasteError {
    /// A raw input is not sorted by index: sort the inputs and retry.
    Unsorted,
    Other(NgError),
}

impl PasteError {
    fn into_ng(self) -> NgError {
        match self {
            PasteError::Other(e) => e,
            PasteError::Unsorted => NgError::should_not_occur("paste: unsorted sorted input"),
        }
    }
}

impl From<NgError> for PasteError {
    fn from(e: NgError) -> Self {
        PasteError::Other(e)
    }
}

/// Write the merge of `tables` to `ofile` (atomically).
fn write_table(
    ofile: &str,
    durable: bool,
    comments: &[String],
    headers: &[String],
    tables: &[Table],
    temp: &TempFiles,
    max_open: usize,
) -> Result<(), PasteError> {
    let mut unsorted = false;
    let r = compression::write_atomically(ofile, |target| {
        let r: Result<(), PasteError> = (|| {
            // Too many inputs to open at once: merge them in groups first.
            let mut intermediate: Vec<Table> = Vec::new();
            let groups: Vec<&[Table]> = if tables.len() > max_open {
                tables.chunks(max_open).collect()
            } else {
                Vec::new()
            };
            let result: Result<(), PasteError> = (|| {
                for group in &groups {
                    intermediate.push(merge_to_temp(group, temp, max_open)?);
                }
                let tables = if groups.is_empty() {
                    tables
                } else {
                    &intermediate[..]
                };
                let mut w = StreamWriter::create_at(target, ofile)?;
                for c in comments {
                    writeln!(w, "# {c}").map_err(write_err(ofile))?;
                }
                writeln!(w, "\t{}", headers.join("\t")).map_err(write_err(ofile))?;
                merge_join(tables, &mut w)?;
                w.finish()?;
                Ok(())
            })();
            for t in &intermediate {
                temp.remove_if_temporary(std::path::Path::new(&t.path));
            }
            result?;
            if durable {
                std::fs::File::open(target)
                    .and_then(|f| f.sync_all())
                    .map_err(write_err(ofile))?;
            }
            Ok(())
        })();
        match r {
            Ok(()) => Ok(()),
            Err(PasteError::Unsorted) => {
                unsorted = true;
                Err(NgError::should_not_occur(
                    "paste: retrying with sorted inputs",
                ))
            }
            Err(PasteError::Other(e)) => Err(e),
        }
    });
    match r {
        Err(_) if unsorted => Err(PasteError::Unsorted),
        r => r.map_err(PasteError::Other),
    }
}

/// Merge `tables` into a headerless temporary table (a step of [`write_table`] with many inputs).
fn merge_to_temp(tables: &[Table], temp: &TempFiles, max_open: usize) -> Result<Table, PasteError> {
    if tables.len() > max_open {
        return Err(NgError::should_not_occur("paste: too many inputs in a group").into());
    }
    let path = temp.new_file("paste_merged.", "tsv")?;
    let p = path.to_string_lossy().into_owned();
    let r = (|| {
        let mut w = std::io::BufWriter::with_capacity(
            1 << 20,
            std::fs::File::create(&path).map_err(write_err(&p))?,
        );
        let ncols = merge_join(tables, &mut w)?;
        w.flush().map_err(write_err(&p))?;
        Ok(ncols)
    })();
    match r {
        Ok(ncols) => Ok(Table {
            path: p,
            kind: TableKind::Sorted { ncols },
        }),
        Err(e) => {
            temp.remove_if_temporary(&path);
            Err(e)
        }
    }
}

/// Sort a raw input table by index into a headerless temporary table (stable, so that of repeated
/// indices the last row still comes last).
fn sort_table(path: &str, temp: &TempFiles) -> NgResult<Table> {
    let mut reader = compression::open_read(path)?;
    let mut line = Vec::new();
    let ncols = if read_line(&mut reader, &mut line).map_err(read_err(path))? {
        count_tabs(strip_cr(&line))
    } else {
        0
    };
    let out = temp.new_file("paste_sorted.", "tsv")?;
    let o = out.to_string_lossy().into_owned();
    let result = (|| {
        let mut sorter = Sorter::new(temp, "paste_sort_run.", extsort::up_to_tab);
        while read_line(&mut reader, &mut line).map_err(read_err(path))? {
            let row = strip_cr(&line);
            if row.is_empty() {
                continue;
            }
            if memchr::memchr(b'\t', row).is_none() {
                return Err(no_tab_error());
            }
            sorter.push(row).map_err(write_err(&o))?;
        }
        let mut w = std::io::BufWriter::with_capacity(
            1 << 20,
            std::fs::File::create(&out).map_err(write_err(&o))?,
        );
        sorter.finish(&mut w).map_err(write_err(&o))?;
        w.flush().map_err(write_err(&o))
    })();
    if let Err(e) = result {
        temp.remove_if_temporary(&out);
        return Err(e);
    }
    Ok(Table {
        path: o,
        kind: TableKind::Sorted { ncols },
    })
}

/// Write the merged rows of `tables` (each sorted by index) to `out`; returns the total number of
/// value columns.
fn merge_join<W: Write>(tables: &[Table], out: &mut W) -> Result<usize, PasteError> {
    let mut sources = tables
        .iter()
        .map(Source::open)
        .collect::<Result<Vec<_>, _>>()?;
    let zeros: Vec<Vec<u8>> = sources.iter().map(|s| b"\t0".repeat(s.ncols)).collect();
    let ncols = sources.iter().map(|s| s.ncols).sum();
    let werr = |e| PasteError::Other(write_err("merged counts")(e));
    let mut index = Vec::new();
    loop {
        let Some(min) = sources.iter().filter_map(|s| s.cur_key()).min() else {
            break;
        };
        index.clear();
        index.extend_from_slice(min);
        out.write_all(&index).map_err(werr)?;
        for (s, z) in sources.iter_mut().zip(&zeros) {
            if s.cur_key() == Some(&index[..]) {
                out.write_all(s.cur_payload()).map_err(werr)?;
                s.advance()?;
            } else {
                out.write_all(z).map_err(werr)?;
            }
        }
        out.write_all(b"\n").map_err(werr)?;
    }
    Ok(ncols)
}

/// A table being read by [`merge_join`]: its current row (after resolving repeated indices) and
/// the next one.
struct Source {
    path: String,
    reader: Box<dyn BufRead>,
    ncols: usize,
    /// Raw input: repeated or decreasing indices mean it must be sorted first.
    check_order: bool,
    cur: Option<Row>,
    next: Option<Row>,
}

/// A table row: the line (without line terminator) and the position of its first TAB, which
/// separates the index from the payload (the payload keeps its leading TAB).
struct Row {
    line: Vec<u8>,
    tab: usize,
}

impl Source {
    fn open(t: &Table) -> Result<Source, PasteError> {
        let mut reader = compression::open_read_inline(&t.path)?;
        let (ncols, check_order) = match t.kind {
            TableKind::Raw => {
                let mut header = Vec::new();
                let ncols = if read_line(&mut reader, &mut header).map_err(read_err(&t.path))? {
                    count_tabs(strip_cr(&header))
                } else {
                    0
                };
                (ncols, true)
            }
            TableKind::Sorted { ncols } => (ncols, false),
        };
        let mut s = Source {
            path: t.path.clone(),
            reader,
            ncols,
            check_order,
            cur: None,
            next: None,
        };
        s.next = s.read_row(None)?;
        s.advance()?;
        Ok(s)
    }

    fn cur_key(&self) -> Option<&[u8]> {
        self.cur.as_ref().map(|r| &r.line[..r.tab])
    }

    fn cur_payload(&self) -> &[u8] {
        let r = self.cur.as_ref().expect("cur_payload at end of table");
        &r.line[r.tab..]
    }

    /// Move to the next row: the last of the rows sharing the next index.
    fn advance(&mut self) -> Result<(), PasteError> {
        let spare = self.cur.take();
        self.cur = self.next.take();
        self.next = self.read_row(spare)?;
        while let (Some(cur), Some(next)) = (&self.cur, &self.next) {
            match next.line[..next.tab].cmp(&cur.line[..cur.tab]) {
                std::cmp::Ordering::Greater => break,
                _ if self.check_order => return Err(PasteError::Unsorted),
                std::cmp::Ordering::Equal => {
                    let spare = self.cur.take();
                    self.cur = self.next.take();
                    self.next = self.read_row(spare)?;
                }
                std::cmp::Ordering::Less => {
                    return Err(NgError::should_not_occur(format!(
                        "paste: intermediate table {} is not sorted",
                        self.path
                    ))
                    .into())
                }
            }
        }
        Ok(())
    }

    /// Read the next non-empty row (reusing `spare`'s allocation), or `None` at the end.
    fn read_row(&mut self, spare: Option<Row>) -> Result<Option<Row>, PasteError> {
        let mut line = spare.map(|r| r.line).unwrap_or_default();
        loop {
            if !read_line(&mut self.reader, &mut line).map_err(read_err(&self.path))? {
                return Ok(None);
            }
            if line.last() == Some(&b'\r') {
                line.pop();
            }
            if line.is_empty() {
                continue;
            }
            let tab = memchr::memchr(b'\t', &line).ok_or_else(no_tab_error)?;
            return Ok(Some(Row { line, tab }));
        }
    }
}

fn count_tabs(line: &[u8]) -> usize {
    memchr::memchr_iter(b'\t', line).count()
}

/// Drop a trailing `\r` (of a `\r\n` line ending; the `\n` is already gone).
fn strip_cr(line: &[u8]) -> &[u8] {
    line.strip_suffix(b"\r").unwrap_or(line)
}

fn no_tab_error() -> NgError {
    NgError::new(NgErrorType::DataError, "Line does not have a TAB character")
}

fn read_err(path: &str) -> impl Fn(std::io::Error) -> NgError + '_ {
    move |e| {
        NgError::new(
            NgErrorType::DataError,
            format!("Could not read counts file {path}: {e}"),
        )
    }
}

fn write_err(path: &str) -> impl Fn(std::io::Error) -> NgError + '_ {
    move |e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write {path}: {e}"),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Paste `inputs` (written as plain or gzipped files) with the given fan-in; return the output
    /// and the number of temporary files left behind.
    fn paste(inputs: &[&str], comments: &[&str], max_open: usize) -> (NgResult<String>, usize) {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let dir = std::env::temp_dir().join(format!(
            "ngless-paste-test-{}-{}",
            std::process::id(),
            N.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let tmpdir = dir.join("tmp");
        let temp = TempFiles::new(&tmpdir, false);
        let paths: Vec<String> = inputs
            .iter()
            .enumerate()
            .map(|(i, text)| {
                // Alternate plain and gzipped inputs.
                let p = dir.join(if i % 2 == 0 {
                    format!("in{i}.txt")
                } else {
                    format!("in{i}.txt.gz")
                });
                let p = p.to_string_lossy().into_owned();
                compression::write_bytes(&p, text.as_bytes()).unwrap();
                p
            })
            .collect();
        let headers: Vec<String> = (0..inputs.len()).map(|i| format!("s{i}")).collect();
        let comments: Vec<String> = comments.iter().map(|c| c.to_string()).collect();
        let ofile = dir.join("out.txt").to_string_lossy().into_owned();
        let r = paste_counts_with(&ofile, true, &comments, &headers, &paths, &temp, max_open)
            .map(|()| std::fs::read_to_string(&ofile).unwrap());
        let left = std::fs::read_dir(&tmpdir).unwrap().count();
        drop(temp);
        let _ = std::fs::remove_dir_all(&dir);
        (r, left)
    }

    /// The previous, whole-file implementation, as the reference.
    fn reference(inputs: &[&str], comments: &[&str]) -> String {
        use std::collections::{BTreeSet, HashMap};
        let mut per_file = Vec::new();
        let mut all = BTreeSet::new();
        for content in inputs {
            let mut lines = content.lines();
            let ncols = lines.next().unwrap_or("").matches('\t').count();
            let mut map = HashMap::new();
            for line in lines.filter(|l| !l.is_empty()) {
                let (index, payload) = line.split_at(line.find('\t').unwrap());
                all.insert(index.to_string());
                map.insert(index.to_string(), payload.to_string());
            }
            per_file.push((ncols, map));
        }
        let mut out = String::new();
        for c in comments {
            out.push_str(&format!("# {c}\n"));
        }
        let headers: Vec<String> = (0..inputs.len()).map(|i| format!("s{i}")).collect();
        out.push_str(&format!("\t{}\n", headers.join("\t")));
        for index in &all {
            out.push_str(index);
            for (ncols, map) in &per_file {
                match map.get(index) {
                    Some(p) => out.push_str(p),
                    None => out.push_str(&"\t0".repeat(*ncols)),
                }
            }
            out.push('\n');
        }
        out
    }

    fn check(inputs: &[&str]) {
        let expected = reference(inputs, &["a comment"]);
        for max_open in [256, 2, 3] {
            let (out, left) = paste(inputs, &["a comment"], max_open);
            assert_eq!(out.unwrap(), expected, "max_open {max_open}");
            assert_eq!(left, 0, "temporary files left behind");
        }
    }

    #[test]
    fn paste_sorted_inputs() {
        check(&[
            "\ts0\n-1\t3\ngeneA\t1\ngeneC\t2.5\n",
            "\ts1\ngeneA\t4\ngeneB\t1\n",
            "\ts2\n",
            "\tx\ty\ngeneB\t1\t2\ngeneD\t0\t7\n",
        ]);
    }

    #[test]
    fn paste_unsorted_and_repeated_inputs() {
        // Out of order (`-1` after `+x`, `b` before `a`) and repeated indices (the last wins).
        check(&[
            "\ts0\n-1\t3\n+x\t1\nb\t2\na\t5\n",
            "\ts1\na\t4\na\t9\nc\t1\n",
            "\ts2\nz\t1\r\n\r\ny\t2\r\n",
            "",
        ]);
    }

    #[test]
    fn paste_many_inputs() {
        let inputs: Vec<String> = (0..10)
            .map(|i| {
                let mut t = format!("\ts{i}\n");
                for g in (i..40).step_by(i + 1) {
                    t.push_str(&format!("g{g:02}\t{}\n", g * 10 + i));
                }
                t
            })
            .collect();
        let refs: Vec<&str> = inputs.iter().map(|s| s.as_str()).collect();
        check(&refs);
    }

    #[test]
    fn paste_rejects_rows_without_tab() {
        let (r, left) = paste(&["\ts0\na\t1\n", "\ts1\nnotab\n"], &[], 256);
        assert!(r.unwrap_err().to_string().contains("TAB"));
        assert_eq!(left, 0);
    }
}
