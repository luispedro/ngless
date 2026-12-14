//! SAM data layer, mirroring `NGLess/Data/Sam.hs`.
//!
//! Parses the 11 mandatory SAM fields plus the optional/extra field block, re-encodes records
//! exactly as `encodeSamLine`, and provides the flag predicates, CIGAR match-size/identity
//! helpers and the `fixCigar` rewrite used by `select`/`as_reads`.

use std::io::BufRead;

use crate::errors::{NgError, NgErrorType, NgResult};

/// One line of a SAM file: either a header (`@...`, kept verbatim) or an alignment record.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SamRecord {
    Header(String),
    Line(SamLine),
}

/// An alignment record, holding all twelve fields (`samExtra` is everything after the qualities).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SamLine {
    pub qname: String,
    pub flag: i64,
    pub rname: String,
    pub pos: i64,
    pub mapq: i64,
    pub cigar: String,
    pub rnext: String,
    pub pnext: i64,
    pub tlen: i64,
    pub seq: String,
    pub qual: String,
    pub extra: String,
}

impl SamLine {
    /// Whether the record carries sequence data (mirrors `hasSequence`: `seq /= "*"`).
    pub fn has_sequence(&self) -> bool {
        self.seq != "*"
    }

    /// Length of the stored sequence (mirrors `samLength`).
    pub fn sam_length(&self) -> i64 {
        self.seq.len() as i64
    }

    /// `isAligned`: flag bit 0x4 (unmapped) is *not* set.
    pub fn is_aligned(&self) -> bool {
        self.flag & 0x4 == 0
    }

    /// `isNegative`: flag bit 0x10 (reverse strand) is set.
    pub fn is_negative(&self) -> bool {
        self.flag & 0x10 != 0
    }

    /// `isPositive`: not [`is_negative`](Self::is_negative).
    pub fn is_positive(&self) -> bool {
        !self.is_negative()
    }

    /// SAM flag bit 0x1: the read is one of a pair.
    pub fn is_paired(&self) -> bool {
        self.flag & 0x1 != 0
    }

    /// SAM flag bit 0x8: the read's mate is unmapped.
    pub fn is_mate_unmapped(&self) -> bool {
        self.flag & 0x8 != 0
    }

    /// The reference the mate aligns to (`RNEXT`, with `=` resolved to `RNAME`).
    pub fn mate_rname(&self) -> &str {
        if self.rnext == "=" {
            &self.rname
        } else {
            &self.rnext
        }
    }

    /// SAM flag bit 0x40 (mirrors `isFirstInPair`).
    pub fn is_first_in_pair(&self) -> bool {
        self.flag & 0x40 != 0
    }

    /// SAM flag bit 0x80 (mirrors `isSecondInPair`).
    pub fn is_second_in_pair(&self) -> bool {
        self.flag & 0x80 != 0
    }

    /// Flag bit 0x100: a secondary alignment.
    pub fn is_secondary(&self) -> bool {
        self.flag & 0x100 != 0
    }

    /// Flag bit 0x800: a supplementary alignment (one part of a chimeric alignment). Its sequence
    /// is often hard-clipped, so it may hold only part of the read.
    pub fn is_supplementary(&self) -> bool {
        self.flag & 0x800 != 0
    }

    /// Look up an integer optional tag (mirrors `samIntTag`): a tab-separated field of the form
    /// `XX:i:<int>`. Returns `None` when absent, not an integer tag, or malformed (e.g. `NM:i`
    /// with no value, or a value that is not a whole in-range integer).
    pub fn int_tag(&self, tname: &str) -> Option<i64> {
        for field in self.extra.split('\t') {
            let b = field.as_bytes();
            if b.len() >= 5 && &b[..2] == tname.as_bytes() && &b[2..5] == b":i:" {
                // `b[4]` is ASCII, so byte 5 is a char boundary.
                if let Some((n, "")) = read_int(&field[5..]) {
                    return Some(n);
                }
            }
        }
        None
    }

    /// `matchSize`: number of read bases consumed by the CIGAR (`M`/`=`/`X`, plus `I` when
    /// `include_i`). Soft/hard clips never count here. Mirrors `matchSize includeI`.
    pub fn match_size(&self, include_i: bool) -> NgResult<i64> {
        match_size_cigar(include_i, false, &self.cigar)
    }

    /// The reference positions the alignment's `M`/`=`/`X` operations cover, as half-open
    /// `[start, end)` blocks in `POS` (1-based) coordinates, in order (this is how htseq-count
    /// places a read on the reference). Clips (`S`/`H`), insertions (`I`) and padding (`P`) take
    /// no reference positions; deletions (`D`) and skipped regions (`N`) are gaps between blocks.
    /// Zero-length operations add no block, and a `*` CIGAR (no alignment) has none.
    pub fn match_blocks(&self) -> NgResult<Vec<(i64, i64)>> {
        let err = || {
            NgError::new(
                NgErrorType::DataError,
                format!(
                    "Could not place the alignment of read '{}' (position {}, CIGAR '{}') on the \
                     reference",
                    self.qname, self.pos, self.cigar
                ),
            )
        };
        let mut blocks = Vec::new();
        if self.cigar == "*" {
            return Ok(blocks);
        }
        let mut at = self.pos;
        for run in cigar_ops(&self.cigar) {
            let (n, code) = run.ok_or_else(err)?;
            match code {
                b'M' | b'=' | b'X' => {
                    let end = at.checked_add(n).ok_or_else(err)?;
                    if n > 0 {
                        blocks.push((at, end));
                    }
                    at = end;
                }
                b'D' | b'N' => at = at.checked_add(n).ok_or_else(err)?,
                _ => {}
            }
        }
        Ok(blocks)
    }

    /// `matchIdentity`: `(matchSize - NM) / matchSize`. Errors if the `NM` tag is missing.
    pub fn match_identity(&self, include_i: bool) -> NgResult<f64> {
        let errors = self.int_tag("NM").ok_or_else(|| {
            NgError::new(
                NgErrorType::DataError,
                format!(
                    "Could not get NM tag for samline {}, extra tags were: {}",
                    self.qname, self.extra
                ),
            )
        })?;
        let len = self.match_size(include_i)?;
        Ok((len - errors) as f64 / len as f64)
    }
}

/// Iterate over the `(length, operation)` runs of a CIGAR string. Each run must be an unsigned
/// decimal length followed by one of the SAM operations `MIDNSHP=X`; the first malformed run (or
/// a length that does not fit an `i64`) yields `None` and ends the iteration. `*` (no alignment)
/// is not a run sequence and so is malformed here.
fn cigar_ops(cigar: &str) -> impl Iterator<Item = Option<(i64, u8)>> + '_ {
    let mut rest = cigar.as_bytes();
    std::iter::from_fn(move || {
        if rest.is_empty() {
            return None;
        }
        let ndigits = rest.iter().take_while(|b| b.is_ascii_digit()).count();
        let run = (ndigits > 0 && ndigits < rest.len())
            .then(|| {
                let op = rest[ndigits];
                let n = rest[..ndigits].iter().try_fold(0i64, |acc, &d| {
                    acc.checked_mul(10)?.checked_add((d - b'0') as i64)
                })?;
                b"MIDNSHP=X".contains(&op).then_some((n, op))
            })
            .flatten();
        rest = if run.is_some() {
            &rest[ndigits + 1..]
        } else {
            &[]
        };
        Some(run)
    })
}

/// Whether a CIGAR field is well formed: `*` or a non-empty sequence of valid runs.
pub fn is_valid_cigar(cigar: &str) -> bool {
    cigar == "*" || (!cigar.is_empty() && cigar_ops(cigar).all(|r| r.is_some()))
}

/// CIGAR match size (mirrors `matchSize'`): sum of run lengths for the operations that consume
/// read bases. `M`/`=`/`X` always count; `S` counts when `include_soft`; `I` counts when
/// `include_i`. An empty CIGAR is 0; a malformed one (including `*`) is a `DataError`.
pub fn match_size_cigar(include_i: bool, include_soft: bool, cigar: &str) -> NgResult<i64> {
    let err = || {
        NgError::new(
            NgErrorType::DataError,
            format!("could not parse cigar '{cigar}'"),
        )
    };
    let mut total = 0i64;
    for run in cigar_ops(cigar) {
        let (n, code) = run.ok_or_else(err)?;
        let add = match code {
            b'M' | b'=' | b'X' => n,
            b'S' if include_soft => n,
            b'I' if include_i => n,
            _ => 0,
        };
        total = total.checked_add(add).ok_or_else(err)?;
    }
    Ok(total)
}

/// `fixCigar prev n`: return a CIGAR representing a sequence of length `n`. If `prev` already
/// matches (counting `M`/`=`/`X`/`S`/`I`), it is returned unchanged; otherwise hard clips (`H`)
/// are rewritten to soft clips (`S`). Errors if neither matches.
pub fn fix_cigar(prev: &str, n: i64) -> NgResult<String> {
    if match_size_cigar(true, true, prev)? == n {
        return Ok(prev.to_string());
    }
    let prev2: String = prev
        .chars()
        .map(|c| if c == 'H' { 'S' } else { c })
        .collect();
    if match_size_cigar(true, true, &prev2)? == n {
        return Ok(prev2);
    }
    Err(NgError::new(
        NgErrorType::DataError,
        format!("Cannot fix CIGAR string \"{prev}\" to represent a sequence of length {n}"),
    ))
}

/// Re-encode an alignment record exactly as `encodeSamLine`: the twelve fields joined by tabs.
pub fn encode_sam_line(l: &SamLine) -> String {
    let mandatory = format!(
        "{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
        l.qname, l.flag, l.rname, l.pos, l.mapq, l.cigar, l.rnext, l.pnext, l.tlen, l.seq, l.qual
    );
    // An 11-column line (no optional fields) is written back without a trailing tab.
    if l.extra.is_empty() {
        mandatory
    } else {
        format!("{mandatory}\t{}", l.extra)
    }
}

/// Whether a raw line is a SAM header line (mirrors `isSamHeaderString`).
pub fn is_header_line(line: &str) -> bool {
    line.starts_with('@')
}

/// Parse one alignment line, mirroring the `samP` `SimpleParser`. Unlike the Haskell parser, an
/// 11-column line (no optional fields) keeps its qualities in `qual` (Haskell left `qual` empty and
/// stored the quality string in `extra`, which lost the qualities in `as_reads`).
pub fn parse_sam_line(line: &str) -> NgResult<SamLine> {
    let err = |what: &str| {
        let ncols = line.split('\t').count();
        let what = if ncols < 11 {
            format!(
                "a SAM line must have at least 11 TAB-separated columns, but this one has {ncols}"
            )
        } else {
            what.to_string()
        };
        let shown: String = line.chars().take(200).collect();
        let ellipsis = if shown.len() < line.len() { "..." } else { "" };
        NgError::new(
            NgErrorType::DataError,
            format!("Could not parse SAM line ({what}): {shown:?}{ellipsis}"),
        )
    };
    let not_int = |col: &str| format!("column {col} must be an integer");
    let r = line;
    let (qname, r) = take_tab(r).ok_or_else(|| err("missing columns"))?;
    let (flag, r) = read_int_tab(r).ok_or_else(|| err(&not_int("2 (FLAG)")))?;
    let (rname, r) = take_tab(r).ok_or_else(|| err("missing columns"))?;
    let (pos, r) = read_int_tab(r).ok_or_else(|| err(&not_int("4 (POS)")))?;
    let (mapq, r) = read_int_tab(r).ok_or_else(|| err(&not_int("5 (MAPQ)")))?;
    let (cigar, r) = take_tab(r).ok_or_else(|| err("missing columns"))?;
    if !is_valid_cigar(cigar) {
        return Err(NgError::new(
            NgErrorType::DataError,
            format!("Invalid CIGAR string {cigar:?} in SAM line {line:?}"),
        ));
    }
    let (rnext, r) = take_tab(r).ok_or_else(|| err("missing columns"))?;
    let (pnext, r) = read_int_tab(r).ok_or_else(|| err(&not_int("8 (PNEXT)")))?;
    let (tlen, r) = read_int_tab(r).ok_or_else(|| err(&not_int("9 (TLEN)")))?;
    let (seq, r) = take_tab(r).ok_or_else(|| err("missing columns"))?;
    let (qual, extra) = take_tab_opt(r);
    Ok(SamLine {
        qname: qname.to_string(),
        flag,
        rname: rname.to_string(),
        pos,
        mapq,
        cigar: cigar.to_string(),
        rnext: rnext.to_string(),
        pnext,
        tlen,
        seq: seq.to_string(),
        qual: qual.to_string(),
        extra: extra.to_string(),
    })
}

/// Parse SAM text into records (mirrors `readSamLine` applied line-by-line).
pub fn parse_sam(text: &str) -> NgResult<Vec<SamRecord>> {
    let mut out = Vec::new();
    for line in text.lines() {
        if line.is_empty() {
            continue;
        }
        if is_header_line(line) {
            out.push(SamRecord::Header(line.to_string()));
        } else {
            out.push(SamRecord::Line(parse_sam_line(line)?));
        }
    }
    Ok(out)
}

/// `tabDelim`: split at the first tab, requiring one to be present.
fn take_tab(input: &str) -> Option<(&str, &str)> {
    input.find('\t').map(|ix| (&input[..ix], &input[ix + 1..]))
}

/// Split at the first tab if present; otherwise the whole input is the field and nothing remains.
fn take_tab_opt(input: &str) -> (&str, &str) {
    match input.find('\t') {
        Some(ix) => (&input[..ix], &input[ix + 1..]),
        None => (input, ""),
    }
}

/// `readIntTab`: read an integer field, which must be followed by the tab separator (so `12x` or
/// `0x10` are rejected rather than silently truncated), and drop that tab.
fn read_int_tab(input: &str) -> Option<(i64, &str)> {
    let (n, rest) = read_int(input)?;
    Some((n, rest.strip_prefix('\t')?))
}

/// Read a leading (optionally signed) integer, mirroring `B8.readInt`. Returns the value and the
/// remaining input starting at the first non-digit.
fn read_int(input: &str) -> Option<(i64, &str)> {
    let (val, i) = read_int_bytes(input.as_bytes())?;
    Some((val, &input[i..]))
}

/// [`read_int`] on bytes: the value and the index of the first byte after the integer. A value
/// that does not fit an `i64` is `None` (not silently wrapped).
fn read_int_bytes(bytes: &[u8]) -> Option<(i64, usize)> {
    let mut i = 0;
    let neg = match bytes.first() {
        Some(b'-') => {
            i = 1;
            true
        }
        Some(b'+') => {
            i = 1;
            false
        }
        _ => false,
    };
    let start = i;
    // Accumulate towards the sign so that `i64::MIN` (whose magnitude exceeds `i64::MAX`) parses.
    let mut val: i64 = 0;
    while i < bytes.len() && bytes[i].is_ascii_digit() {
        let d = (bytes[i] - b'0') as i64;
        val = val.checked_mul(10)?;
        val = if neg {
            val.checked_sub(d)?
        } else {
            val.checked_add(d)?
        };
        i += 1;
    }
    if i == start {
        return None;
    }
    Some((val, i))
}

/// A streaming reader over the *text* of a SAM/BAM file: transparently decompresses gzip
/// (via `compression::open_read`) and decodes BAM by piping `samtools view -h` (mirrors
/// `samBamConduit`). Unlike `read_sam_text`, the whole file is never held in memory.
pub struct SamReader {
    inner: Box<dyn BufRead>,
    /// The `samtools` child for BAM input; kept alive so its stdout stays open and `wait()`-ed
    /// on EOF to surface a non-zero exit.
    child: Option<std::process::Child>,
    /// Thread draining the child's stderr. It must run concurrently with our reads of stdout:
    /// were stderr only read at EOF, a chatty samtools could fill the stderr pipe buffer, stop
    /// producing stdout, and deadlock against our blocking read.
    stderr_thread: Option<std::thread::JoinHandle<String>>,
    buf: String,
}

impl SamReader {
    /// Read the next line (newline stripped). `None` at EOF, at which point the BAM child (if any)
    /// is waited on and a non-zero exit is reported as an error.
    fn next_line(&mut self) -> NgResult<Option<String>> {
        self.buf.clear();
        let n = self.inner.read_line(&mut self.buf).map_err(|e| {
            NgError::new(
                NgErrorType::DataError,
                format!("Could not read SAM input: {e}"),
            )
        })?;
        if n == 0 {
            self.finish()?;
            return Ok(None);
        }
        if self.buf.ends_with('\n') {
            self.buf.pop();
            if self.buf.ends_with('\r') {
                self.buf.pop();
            }
        }
        Ok(Some(std::mem::take(&mut self.buf)))
    }

    /// Wait for the BAM `samtools` child (if any) and error on a non-zero exit.
    fn finish(&mut self) -> NgResult<()> {
        if let Some(mut child) = self.child.take() {
            let stderr = self
                .stderr_thread
                .take()
                .and_then(|t| t.join().ok())
                .unwrap_or_default();
            let status = child.wait().map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("samtools view failed: {e}"),
                )
            })?;
            if !status.success() {
                return Err(NgError::new(
                    NgErrorType::SystemError,
                    format!(
                        "Failed samtools view ({}).\nError message was:\n{stderr}",
                        crate::errors::describe_exit(&status)
                    ),
                ));
            }
        }
        Ok(())
    }
}

/// Open a SAM/BAM file for streaming line-by-line (BAM decoded via samtools, gzip transparent).
pub fn open_sam(path: &str) -> NgResult<SamReader> {
    if path.ends_with(".bam") {
        let mut child = crate::samtools::bam_to_sam_child(path)?;
        let stdout = child.stdout.take().ok_or_else(|| {
            NgError::new(
                NgErrorType::SystemError,
                "samtools view: no stdout pipe".to_string(),
            )
        })?;
        let stderr_thread = child.stderr.take().map(|mut e| {
            std::thread::spawn(move || {
                use std::io::Read;
                let mut s = String::new();
                let _ = e.read_to_string(&mut s);
                s
            })
        });
        Ok(SamReader {
            inner: Box::new(std::io::BufReader::new(stdout)),
            child: Some(child),
            stderr_thread,
            buf: String::new(),
        })
    } else {
        Ok(SamReader {
            inner: crate::compression::open_read(path)?,
            child: None,
            stderr_thread: None,
            buf: String::new(),
        })
    }
}

/// One grouping unit of a SAM file: a header line (verbatim) or a group of alignment records
/// (with their original raw lines) that share a read name. Mirrors `readSamGroupsAsConduit`'s
/// output: header lines are each their own item; consecutive alignment lines with the same read
/// name (and, when not `paired`, the same first-in-pair bit) form one data group.
pub enum SamItem {
    Header(String),
    Data(Vec<(SamLine, String)>),
}

/// A source of SAM lines (terminator stripped) for [`SamGroups`]: `None` at the end.
pub trait SamLines {
    fn next_line(&mut self) -> NgResult<Option<String>>;
}

impl SamLines for SamReader {
    fn next_line(&mut self) -> NgResult<Option<String>> {
        SamReader::next_line(self)
    }
}

/// Lazy iterator over `SamItem`s, the streaming analogue of the old whole-file `group_sam`.
pub struct SamGroups<L: SamLines = SamReader> {
    reader: L,
    paired: bool,
    cur: Vec<(SamLine, String)>,
    cur_key: Option<(String, bool)>,
    /// A line already read but not yet consumed (held back to start the next group/header).
    pending: Option<String>,
    done: bool,
}

/// Open `path` and group its records the way `select` does (see `SamItem`).
pub fn group_sam_stream(path: &str, paired: bool) -> NgResult<SamGroups> {
    Ok(SamGroups::new(open_sam(path)?, paired))
}

impl<L: SamLines> SamGroups<L> {
    fn new(reader: L, paired: bool) -> Self {
        SamGroups {
            reader,
            paired,
            cur: Vec::new(),
            cur_key: None,
            pending: None,
            done: false,
        }
    }
}

impl<L: SamLines> Iterator for SamGroups<L> {
    type Item = NgResult<SamItem>;

    fn next(&mut self) -> Option<NgResult<SamItem>> {
        if self.done {
            return None;
        }
        loop {
            let line = match self.pending.take() {
                Some(l) => l,
                None => match self.reader.next_line() {
                    Ok(Some(l)) => l,
                    Ok(None) => {
                        self.done = true;
                        if !self.cur.is_empty() {
                            self.cur_key = None;
                            return Some(Ok(SamItem::Data(std::mem::take(&mut self.cur))));
                        }
                        return None;
                    }
                    Err(e) => {
                        self.done = true;
                        return Some(Err(e));
                    }
                },
            };
            if line.is_empty() {
                continue;
            }
            if is_header_line(&line) {
                if !self.cur.is_empty() {
                    self.pending = Some(line);
                    self.cur_key = None;
                    return Some(Ok(SamItem::Data(std::mem::take(&mut self.cur))));
                }
                return Some(Ok(SamItem::Header(line)));
            }
            let sl = match parse_sam_line(&line) {
                Ok(s) => s,
                Err(e) => {
                    self.done = true;
                    return Some(Err(e));
                }
            };
            let key = (
                sl.qname.clone(),
                if self.paired {
                    false
                } else {
                    sl.is_first_in_pair()
                },
            );
            if self.cur_key.as_ref() == Some(&key) {
                self.cur.push((sl, line));
            } else if !self.cur.is_empty() {
                self.pending = Some(line);
                self.cur_key = None;
                return Some(Ok(SamItem::Data(std::mem::take(&mut self.cur))));
            } else {
                self.cur_key = Some(key);
                self.cur.push((sl, line));
            }
        }
    }
}

/// A block of raw SAM lines, cut by [`RawSamBlocks`] so that it never splits a read group (nor a
/// header): grouping its lines on their own (see [`RawSamBlock::items`]) yields exactly the items
/// that [`group_sam_stream`] yields for the same stretch of the file — including where an error
/// is reported.
///
/// Cutting is cheap (it only looks at the read name, plus the flag for unpaired grouping), so it
/// runs on one thread while the expensive part — parsing the records and whatever is done with
/// them — runs in parallel on the blocks.
#[derive(Debug, Default)]
pub struct RawSamBlock {
    /// Non-empty lines, terminator-normalised, each followed by `\n`.
    data: Vec<u8>,
    /// Whether the last line of `data` is a look-ahead copy of the first line of the next block.
    /// `SamGroups` only closes a group once it has read (and parsed) the following line, so a
    /// malformed line there makes it drop that group and report the error; keeping the line
    /// here reproduces that. The look-ahead line's own item belongs to the next block and is not
    /// yielded.
    lookahead: bool,
    /// A read error (or a failed BAM decode) that ends the stream right after `data`.
    error: Option<NgError>,
    /// The file the block was read from (for error messages).
    path: std::sync::Arc<str>,
}

impl RawSamBlock {
    /// Group the block's lines into [`SamItem`]s with the same logic (and errors) as
    /// [`group_sam_stream`].
    pub fn items(&self, paired: bool) -> RawSamItems<'_> {
        let lines = BlockLines {
            rest: &self.data,
            error: self.error.clone(),
        };
        RawSamItems {
            groups: SamGroups::new(lines, paired),
            held: None,
            pending_err: None,
            lookahead: self.lookahead,
            path: &self.path,
        }
    }
}

/// Iterator over the items of a [`RawSamBlock`] (see [`RawSamBlock::items`]).
pub struct RawSamItems<'a> {
    groups: SamGroups<BlockLines<'a>>,
    /// The latest item, held back until we know it is not the look-ahead line's.
    held: Option<SamItem>,
    /// An error to report once the held item has been yielded.
    pending_err: Option<NgError>,
    lookahead: bool,
    path: &'a str,
}

/// Add the name of the SAM file to a data error raised while parsing it.
pub fn in_file(path: &str) -> impl Fn(NgError) -> NgError + '_ {
    move |e: NgError| {
        if e.kind != NgErrorType::DataError || e.message.starts_with("In SAM file '") {
            return e;
        }
        NgError::new(e.kind, format!("In SAM file '{path}': {}", e.message))
    }
}

impl Iterator for RawSamItems<'_> {
    type Item = NgResult<SamItem>;

    fn next(&mut self) -> Option<NgResult<SamItem>> {
        let path = self.path;
        self.next_inner().map(|r| r.map_err(in_file(path)))
    }
}

impl RawSamItems<'_> {
    fn next_inner(&mut self) -> Option<NgResult<SamItem>> {
        if !self.lookahead {
            return self.groups.next();
        }
        if let Some(e) = self.pending_err.take() {
            return Some(Err(e));
        }
        loop {
            match self.groups.next() {
                Some(Ok(item)) => {
                    if let Some(prev) = self.held.replace(item) {
                        return Some(Ok(prev));
                    }
                }
                // An error can only come from a line before the look-ahead one or from the
                // look-ahead line itself (whose item then never forms), so the held item is a
                // complete one of this block.
                Some(Err(e)) => {
                    return match self.held.take() {
                        Some(prev) => {
                            self.pending_err = Some(e);
                            Some(Ok(prev))
                        }
                        None => Some(Err(e)),
                    };
                }
                // The look-ahead line always starts a new item, so the last item is its own and
                // belongs to the next block: drop it.
                None => {
                    self.held = None;
                    return None;
                }
            }
        }
    }
}

/// The lines of a [`RawSamBlock`], validated as UTF-8 like [`SamReader`] does, followed by the
/// block's trailing error, if any.
pub struct BlockLines<'a> {
    rest: &'a [u8],
    error: Option<NgError>,
}

impl SamLines for BlockLines<'_> {
    fn next_line(&mut self) -> NgResult<Option<String>> {
        let Some(i) = memchr::memchr(b'\n', self.rest) else {
            return match self.error.take() {
                Some(e) => Err(e),
                None => Ok(None),
            };
        };
        let line = &self.rest[..i];
        self.rest = &self.rest[i + 1..];
        match std::str::from_utf8(line) {
            Ok(l) => Ok(Some(l.to_string())),
            Err(_) => Err(NgError::new(
                NgErrorType::DataError,
                "Could not read SAM input: stream did not contain valid UTF-8",
            )),
        }
    }
}

/// Cuts a SAM/BAM stream into [`RawSamBlock`]s of (up to) `items_per_block` items, where an item
/// is a header line or a read group, as in [`SamItem`].
pub struct RawSamBlocks {
    reader: SamReader,
    paired: bool,
    items_per_block: usize,
    /// Grouping key (read name, first-in-pair bit) of the last alignment line read, valid if
    /// `in_group` (i.e., a following line with the same key continues its group).
    cur_qname: Vec<u8>,
    cur_first: bool,
    in_group: bool,
    /// A line already read (with its `\n`) that starts the next block.
    carry: Vec<u8>,
    capacity_hint: usize,
    done: bool,
    path: std::sync::Arc<str>,
}

/// Open `path` (see [`open_sam`]) and cut it into blocks of `items_per_block` items, for grouping
/// with `paired` (see [`group_sam_stream`]).
pub fn raw_sam_blocks(path: &str, paired: bool, items_per_block: usize) -> NgResult<RawSamBlocks> {
    Ok(RawSamBlocks {
        reader: open_sam(path)?,
        paired,
        items_per_block: items_per_block.max(1),
        cur_qname: Vec::new(),
        cur_first: false,
        in_group: false,
        carry: Vec::new(),
        capacity_hint: 0,
        done: false,
        path: path.into(),
    })
}

impl RawSamBlocks {
    /// Whether `line` (a non-empty line) starts a new item, updating the current group key. Must
    /// agree with `SamGroups`: a header is always its own item; an alignment line continues the
    /// current group iff its key equals the previous alignment line's (with no header between).
    /// Returns `None` if the key cannot be extracted: the line is then malformed and parsing it
    /// fails (`parse_sam_line` reads the same two fields first).
    fn starts_item(&mut self, line: &[u8]) -> Option<bool> {
        if line[0] == b'@' {
            self.in_group = false;
            return Some(true);
        }
        let tab = memchr::memchr(b'\t', line)?;
        let qname = &line[..tab];
        let first = if self.paired {
            false
        } else {
            let (flag, _) = read_int_bytes(&line[tab + 1..])?;
            flag & 0x40 != 0
        };
        if self.in_group && self.cur_qname == qname && self.cur_first == first {
            return Some(false);
        }
        self.cur_qname.clear();
        self.cur_qname.extend_from_slice(qname);
        self.cur_first = first;
        self.in_group = true;
        Some(true)
    }
}

impl Iterator for RawSamBlocks {
    type Item = NgResult<RawSamBlock>;

    fn next(&mut self) -> Option<NgResult<RawSamBlock>> {
        if self.done && self.carry.is_empty() {
            return None;
        }
        let mut data = Vec::with_capacity(self.capacity_hint.max(self.carry.len()));
        let mut n_items = 0;
        if !self.carry.is_empty() {
            data.append(&mut self.carry);
            n_items = 1;
        }
        let mut lookahead = false;
        let mut error = None;
        while !self.done {
            let start = data.len();
            match self.reader.inner.read_until(b'\n', &mut data) {
                Ok(0) => {
                    self.done = true;
                    // EOF: wait for the BAM `samtools` child (if any), as `SamReader` does.
                    if let Err(e) = self.reader.finish() {
                        error = Some(e);
                    }
                    break;
                }
                Ok(_) => {}
                Err(e) => {
                    // Whatever `read_until` appended is not a usable line (`read_line` would have
                    // discarded it too).
                    data.truncate(start);
                    self.done = true;
                    error = Some(NgError::new(
                        NgErrorType::DataError,
                        format!("Could not read SAM input: {e}"),
                    ));
                    break;
                }
            }
            if data.last() == Some(&b'\n') {
                data.pop();
                if data.last() == Some(&b'\r') {
                    data.pop();
                }
            }
            if data.len() == start {
                // Empty lines are skipped (as `SamGroups` does).
                continue;
            }
            let starts_item = match self.starts_item(&data[start..]) {
                Some(s) => s,
                None => {
                    // Malformed line: parsing it reports the error, after which nothing more is
                    // read (as with `SamGroups`). Keep it in this block so the error comes right
                    // after the group it interrupts.
                    data.push(b'\n');
                    self.done = true;
                    break;
                }
            };
            data.push(b'\n');
            if starts_item {
                if n_items == self.items_per_block {
                    self.carry = data[start..].to_vec();
                    lookahead = true;
                    break;
                }
                n_items += 1;
            }
        }
        if data.is_empty() && error.is_none() {
            return None;
        }
        self.capacity_hint = data.len() + data.len() / 8;
        Some(Ok(RawSamBlock {
            data,
            lookahead,
            error,
            path: self.path.clone(),
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_and_flags() {
        let sam = "@HD\tVN:1.0\n\
                   r1\t77\t*\t0\t0\t*\t*\t0\t0\tACGT\tIIII\tAS:i:0\n\
                   r1\t141\t*\t0\t0\t*\t*\t0\t0\tTTTT\tHHHH\tNM:i:2\n";
        let recs = parse_sam(sam).unwrap();
        assert_eq!(recs.len(), 3);
        assert!(matches!(recs[0], SamRecord::Header(_)));
        match (&recs[1], &recs[2]) {
            (SamRecord::Line(a), SamRecord::Line(b)) => {
                assert_eq!(a.qname, "r1");
                assert!(a.is_first_in_pair() && !a.is_second_in_pair());
                assert!(b.is_second_in_pair() && !b.is_first_in_pair());
                assert!(a.has_sequence());
                assert_eq!(a.qual, "IIII");
                assert_eq!(a.extra, "AS:i:0");
                assert_eq!(b.int_tag("NM"), Some(2));
            }
            _ => panic!("expected two alignment lines"),
        }
    }

    #[test]
    fn encode_round_trips_with_extra() {
        let line = "ER9\t73\tg1\t1504\t0\t44M23S\t=\t1504\t0\tACGT\tHHHH\tNM:i:0\tMD:Z:44";
        let l = parse_sam_line(line).unwrap();
        assert_eq!(encode_sam_line(&l), line);
    }

    #[test]
    fn eleven_field_line() {
        // No optional fields: the qualities stay in `qual`, and the line round-trips.
        let line = "r\t0\t*\t0\t0\t*\t*\t0\t0\tACGT\tIIII";
        let l = parse_sam_line(line).unwrap();
        assert_eq!(l.qual, "IIII");
        assert_eq!(l.extra, "");
        assert_eq!(encode_sam_line(&l), line);
    }

    #[test]
    fn star_sequence_has_none() {
        let sam = "r1\t4\t*\t0\t0\t*\t*\t0\t0\t*\t*\tNM:i:0\n";
        let recs = parse_sam(sam).unwrap();
        match &recs[0] {
            SamRecord::Line(l) => assert!(!l.has_sequence()),
            _ => panic!(),
        }
    }

    #[test]
    fn match_size_and_identity() {
        let line = "r\t0\tg\t1\t0\t44M23S\t=\t1\t0\tACGT\tHHHH\tNM:i:0";
        let l = parse_sam_line(line).unwrap();
        assert_eq!(l.match_size(false).unwrap(), 44);
        assert_eq!(l.match_size_cigar_for_test(true, true), 67);
        assert_eq!(l.match_identity(false).unwrap(), 1.0);
    }

    // Mirrors Tests/Select.hs `case_matchSize1..3`, `case_match_identity_soft` and
    // `case_isAligned_raw`: match sizes for real alignments with deletions, soft and hard clips
    // and an insertion, plus the soft-clip identity and the aligned-flag check.
    #[test]
    fn match_size_and_identity_real_alignments() {
        // 26M3D9M3D6M6D8M2D21M: only the M runs consume read bases -> 26+9+6+8+21 = 70.
        let complex = "SRR070372.3\t16\tV\t7198336\t21\t26M3D9M3D6M6D8M2D21M\t*\t0\t0\tCCCTTATGCAGGTCTTAACACAATTCTTGTATGTTCCATCGTTCTCCAGAATGAATATCAATGATACCAA\t014<<BBBBDDFFFDDDDFHHFFD?@??DBBBB5555::?=BBBBDDF@BBFHHHHHHHFFFFFD@@@@@\tNM:i:14\tMD:Z:26^TTT9^TTC6^TTTTTT8^AA21\tAS:i:3\tXS:i:0";
        let complex = parse_sam_line(complex).unwrap();
        assert_eq!(complex.match_size(true).unwrap(), 26 + 9 + 6 + 8 + 21);
        assert!(complex.is_aligned());

        // 69M16S: soft clips do not count -> 69.
        let simple = "simulated:1:1:38:663#0\t0\tRef1\t1018\t3\t69M16S\t=\t1018\t0\tTTCGAGAAGATGGGTATCGTGGGAAATAACGGAACGGGGAAGTCTACCTTCATCAAGATGCTGCTGGGCTTGGTGAAACCCGACA\tIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIIII\tNM:i:5\tMD:Z:17T5T14A2A2G24\tAS:i:44\tXS:i:40";
        let simple = parse_sam_line(simple).unwrap();
        assert_eq!(simple.match_size(true).unwrap(), 69);

        // 5M1I40M54H: the insertion counts (include_i), hard clips do not -> 5+1+40 = 46.
        let refinsert = "SRR6028238.2619770\t417\tX\t1319005\t0\t5M1I40M54H\t=\t2019245\t700291\tTTTTCCGCTGAATATGCCCAAAGTGCAACAACGACGACCGCCGCCA\t@DDDEDDDDBDDDEEECDDDDDCAACCCCBBDDDBBBBBB<@BBDB\tNM:i:1\tMD:Z:45\tMC:Z:51M50H\tAS:i:40";
        let refinsert = parse_sam_line(refinsert).unwrap();
        assert_eq!(refinsert.match_size(true).unwrap(), 46);

        // 40M with NM:i:1 -> identity (40-1)/40 = 0.975.
        let soft = "IRIS:7:3:1046:1723#0\t4\t*\t0\t0\t40M\t*\t0\t0\tAAAAAAAAAAAAAAAAAAAATTTAAA\taaaaaaaaaaaaaaaaaa`abbba`^\tAS:i:0\tXS:i:0\tNM:i:1";
        let soft = parse_sam_line(soft).unwrap();
        assert_eq!(soft.match_identity(true).unwrap(), 0.975);
    }

    #[test]
    fn fix_cigar_rewrites_hard_to_soft() {
        // 19H48M consumes 48 read bases; to represent length 67 the H must become S.
        assert_eq!(fix_cigar("19H48M", 67).unwrap(), "19S48M");
        // Already correct: returned unchanged.
        assert_eq!(fix_cigar("44M23S", 67).unwrap(), "44M23S");
        assert!(fix_cigar("10M", 99).is_err());
    }

    #[test]
    fn too_few_fields_errors() {
        assert!(parse_sam("r1\t0\t*\n").is_err());
    }

    /// Reference (whole-file) grouping: the same logic the streaming `SamGroups` replaces. Used to
    /// pin the streaming iterator to its in-memory analogue.
    fn group_sam_whole(text: &str, paired: bool) -> Vec<SamItem> {
        let mut items = Vec::new();
        let mut cur: Vec<(SamLine, String)> = Vec::new();
        let mut cur_key: Option<(String, bool)> = None;
        for line in text.lines() {
            if line.is_empty() {
                continue;
            }
            if is_header_line(line) {
                if !cur.is_empty() {
                    items.push(SamItem::Data(std::mem::take(&mut cur)));
                }
                cur_key = None;
                items.push(SamItem::Header(line.to_string()));
                continue;
            }
            let sl = parse_sam_line(line).unwrap();
            let key = (
                sl.qname.clone(),
                if paired { false } else { sl.is_first_in_pair() },
            );
            if cur_key.as_ref() == Some(&key) {
                cur.push((sl, line.to_string()));
            } else {
                if !cur.is_empty() {
                    items.push(SamItem::Data(std::mem::take(&mut cur)));
                }
                cur_key = Some(key);
                cur.push((sl, line.to_string()));
            }
        }
        if !cur.is_empty() {
            items.push(SamItem::Data(cur));
        }
        items
    }

    fn item_shape(it: &SamItem) -> String {
        match it {
            SamItem::Header(h) => format!("H:{h}"),
            SamItem::Data(g) => {
                let raws: Vec<&str> = g.iter().map(|(_, raw)| raw.as_str()).collect();
                format!("D:{}", raws.join("|"))
            }
        }
    }

    #[test]
    fn stream_grouping_matches_whole_file() {
        // Headers, a singleton, an unpaired mate pair, and a 3-record same-name group.
        let sam = "@HD\tVN:1.0\n\
                   @SQ\tSN:g1\tLN:100\n\
                   r1\t0\tg1\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\tNM:i:0\n\
                   r2\t77\tg1\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\tNM:i:0\n\
                   r2\t141\tg1\t1\t60\t4M\t*\t0\t0\tTTTT\tHHHH\tNM:i:0\n\
                   r3\t0\tg1\t1\t60\t4M\t*\t0\t0\tAAAA\tIIII\tNM:i:0\n\
                   r3\t0\tg1\t5\t60\t4M\t*\t0\t0\tCCCC\tIIII\tNM:i:0\n";
        let dir = std::env::temp_dir();
        for paired in [true, false] {
            let path = dir.join(format!("ngless_sam_stream_test_{paired}.sam"));
            std::fs::write(&path, sam).unwrap();
            let want: Vec<String> = group_sam_whole(sam, paired)
                .iter()
                .map(item_shape)
                .collect();
            let got: Vec<String> = group_sam_stream(&path.to_string_lossy(), paired)
                .unwrap()
                .map(|it| item_shape(&it.unwrap()))
                .collect();
            assert_eq!(got, want, "paired={paired}");
            std::fs::remove_file(&path).ok();
        }
    }

    impl SamLine {
        fn match_size_cigar_for_test(&self, include_i: bool, include_soft: bool) -> i64 {
            match_size_cigar(include_i, include_soft, &self.cigar).unwrap()
        }
    }

    /// Items (shapes, or the error message), up to and including the first error.
    fn shapes_upto_err(it: impl Iterator<Item = NgResult<SamItem>>) -> Vec<Result<String, String>> {
        let mut out = Vec::new();
        for item in it {
            match item {
                Ok(i) => out.push(Ok(item_shape(&i))),
                Err(e) => {
                    out.push(Err(e.message));
                    break;
                }
            }
        }
        out
    }

    #[test]
    fn raw_blocks_group_like_stream() {
        let rec = |q: &str, flag: u32| {
            format!("{q}\t{flag}\tg1\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\tNM:i:0\n")
        };
        let mut big = String::from("@HD\tVN:1.0\n@SQ\tSN:g1\tLN:100\n");
        for i in 0..50 {
            let q = format!("r{}", i / 3);
            big.push_str(&rec(&q, if i % 2 == 0 { 65 } else { 129 }));
            if i == 20 {
                big.push_str("@CO\tmid-stream header\n\n");
            }
        }
        let cases: Vec<Vec<u8>> = vec![
            b"".to_vec(),
            b"@HD\tVN:1.0\n".to_vec(),
            big.clone().into_bytes(),
            // CRLF, blank lines, no trailing newline.
            format!(
                "@HD\tVN:1.0\r\n\r\n{}\n{}",
                rec("a", 0).replace('\n', "\r\n"),
                rec("a", 0).trim_end()
            )
            .into_bytes(),
            // Same name on both sides of a header: two groups.
            format!("{}@CO\tx\n{}", rec("a", 0), rec("a", 0)).into_bytes(),
            // Malformed lines (no tab; too few fields; bad flag) after some good groups.
            format!("{}{}garbage\n{}", rec("a", 0), rec("b", 0), rec("c", 0)).into_bytes(),
            format!("{}{}b\t0\t*\n{}", rec("a", 0), rec("b", 0), rec("c", 0)).into_bytes(),
            format!(
                "{}{}b\tx\t*\t0\t0\t*\t*\t0\t0\tA\tI\n",
                rec("a", 0),
                rec("b", 0)
            )
            .into_bytes(),
            // Invalid UTF-8 in a record.
            [
                rec("a", 0).as_bytes(),
                b"b\xff\t0\tg1\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\n",
                rec("c", 0).as_bytes(),
            ]
            .concat(),
        ];
        let dir = std::env::temp_dir();
        for (ci, text) in cases.iter().enumerate() {
            let path = dir.join(format!(
                "ngless_raw_blocks_test_{}_{ci}.sam",
                std::process::id()
            ));
            std::fs::write(&path, text).unwrap();
            let path = path.to_string_lossy().to_string();
            for paired in [true, false] {
                let want = shapes_upto_err(group_sam_stream(&path, paired).unwrap());
                for block in [1, 2, 3, 1000] {
                    let mut got = Vec::new();
                    'outer: for b in raw_sam_blocks(&path, paired, block).unwrap() {
                        let b = match b {
                            Ok(b) => b,
                            Err(e) => {
                                got.push(Err(e.message));
                                break;
                            }
                        };
                        for r in shapes_upto_err(b.items(paired)) {
                            let is_err = r.is_err();
                            // Block items name the file in their errors; the stream does not.
                            let prefix = format!("In SAM file '{path}': ");
                            let r =
                                r.map_err(|e| e.strip_prefix(&prefix).unwrap_or(&e).to_string());
                            got.push(r);
                            if is_err {
                                break 'outer;
                            }
                        }
                    }
                    assert_eq!(got, want, "case {ci}, paired={paired}, block={block}");
                }
            }
            std::fs::remove_file(&path).ok();
        }
    }

    #[test]
    fn raw_blocks_have_the_requested_number_of_items() {
        let mut text = String::from("@HD\tVN:1.0\n");
        for i in 0..10 {
            for _ in 0..2 {
                text.push_str(&format!("r{i}\t0\t*\t0\t0\t*\t*\t0\t0\tA\tI\n"));
            }
        }
        let path =
            std::env::temp_dir().join(format!("ngless_raw_blocks_n_{}.sam", std::process::id()));
        std::fs::write(&path, &text).unwrap();
        let n: Vec<usize> = raw_sam_blocks(&path.to_string_lossy(), true, 4)
            .unwrap()
            .map(|b| b.unwrap().items(true).count())
            .collect();
        std::fs::remove_file(&path).ok();
        // 1 header + 10 groups = 11 items.
        assert_eq!(n, vec![4, 4, 3]);
    }

    #[test]
    fn malformed_optional_tags_do_not_panic() {
        let with_extra = |extra: &str| {
            parse_sam_line(&format!("r\t0\tg\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\t{extra}")).unwrap()
        };
        assert_eq!(with_extra("NM:i").int_tag("NM"), None);
        assert_eq!(with_extra("NM:i:").int_tag("NM"), None);
        assert_eq!(with_extra("NMxix3").int_tag("NM"), None);
        assert_eq!(with_extra("NM:i:3x").int_tag("NM"), None);
        assert_eq!(with_extra("NM:Z:3").int_tag("NM"), None);
        assert_eq!(with_extra("éé:i:3").int_tag("NM"), None);
        assert_eq!(with_extra("NM:i:99999999999999999999").int_tag("NM"), None);
        assert_eq!(with_extra("XA:Z:x\tNM:i:-3").int_tag("NM"), Some(-3));
        assert!(with_extra("NM:i").match_identity(false).is_err());
    }

    #[test]
    fn malformed_mandatory_fields_are_rejected() {
        let line = |flag: &str, cigar: &str| {
            parse_sam_line(&format!(
                "r\t{flag}\tg\t1\t60\t{cigar}\t*\t0\t0\tACGT\tIIII"
            ))
        };
        assert!(line("0", "4M").is_ok());
        assert!(line("0", "*").is_ok());
        assert!(line("0x10", "4M").is_err());
        assert!(line("16 ", "4M").is_err());
        assert!(line("99999999999999999999", "4M").is_err());
        for cigar in [
            "",
            "4",
            "M",
            "4Q",
            "-4M",
            "4M3",
            "4M*",
            "4é",
            "99999999999999999999M",
        ] {
            assert!(line("0", cigar).is_err(), "{cigar:?} should be rejected");
        }
        // The full i64 range is accepted.
        let l = parse_sam_line("r\t0\tg\t1\t60\t*\t*\t0\t-9223372036854775808\t*\t*").unwrap();
        assert_eq!(l.tlen, i64::MIN);
    }

    #[test]
    fn match_blocks_follow_reference_consuming_operations() {
        let blocks = |pos: i64, cigar: &str| {
            let l = parse_sam_line(&format!("r\t0\tg\t{pos}\t60\t{cigar}\t*\t0\t0\t*\t*")).unwrap();
            l.match_blocks().unwrap()
        };
        assert_eq!(blocks(10, "5M"), vec![(10, 15)]);
        assert_eq!(blocks(1, "2M5D2M"), vec![(1, 3), (8, 10)]);
        assert_eq!(blocks(100, "3S4M2I4M7H"), vec![(100, 104), (104, 108)]);
        assert_eq!(blocks(100, "10M200N10M"), vec![(100, 110), (310, 320)]);
        assert_eq!(blocks(5, "2=1X0M2P3="), vec![(5, 7), (7, 8), (8, 11)]);
        assert_eq!(blocks(5, "*"), Vec::<(i64, i64)>::new());
        let overflow = parse_sam_line(&format!(
            "r\t0\tg\t{}\t60\t10M\t*\t0\t0\t*\t*",
            i64::MAX - 1
        ))
        .unwrap();
        assert!(overflow.match_blocks().is_err());
    }

    #[test]
    fn match_size_rejects_bad_cigars() {
        assert_eq!(match_size_cigar(true, true, "").unwrap(), 0);
        assert_eq!(match_size_cigar(true, true, "2S3M1I4D").unwrap(), 6);
        for cigar in ["*", "4é", "3Z", "M", "9223372036854775807M1M"] {
            assert!(match_size_cigar(true, true, cigar).is_err(), "{cigar:?}");
        }
    }
}
