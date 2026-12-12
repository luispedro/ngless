//! FASTQ data layer and read trimming, mirroring `NGLess/Data/FastQ.hs`,
//! `NGLess/Interpretation/Substrim.hs`, and `compatibleHeader` from
//! `NGLess/Interpretation/FastQ.hs`.
//!
//! This holds the `ShortRead` record, streaming FASTQ encode/decode (including the raw
//! chunking used to parse reads on worker threads, see [`raw_fastq_chunks`]), encoding
//! detection, QC statistics, and the `substrim`/`endstrim`/`smoothtrim` trimming algorithms.
//! Compressed I/O lives in [`crate::compression`]; the `preprocess` block itself is run by
//! [`crate::interpret`].

use std::io::BufRead;
use std::path::PathBuf;

use crate::errors::{NgError, NgErrorType, NgResult};

/// A single read, with qualities already decoded to integer values.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ShortRead {
    pub header: String,
    pub sequence: String,
    pub qualities: Vec<i8>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FastQEncoding {
    Sanger,
    Solexa,
}

/// A FASTQ file on disk together with its quality encoding (mirrors `FastQFilePath`).
///
/// NGLess read sets are file-backed, not in-memory: `fastq` references the original input
/// file, `preprocess` streams it to a fresh temp file, and `write` copies/recompresses the
/// current file. Keeping the data on disk is what makes `write` of an un-preprocessed read
/// set byte-identical to its input (preserving the original `+`-comment lines and encoding).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FastQFilePath {
    pub encoding: FastQEncoding,
    pub path: PathBuf,
}

/// A set of FASTQ files (mirrors `ReadSet`). Single-end read sets have an empty `pairs` and
/// one or more `singletons`; paired-end support arrives in a later milestone.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReadSet {
    pub pairs: Vec<(FastQFilePath, FastQFilePath)>,
    pub singletons: Vec<FastQFilePath>,
}

/// The name the mates of a pair share: the header's first word, without the leading `@` and
/// without a trailing mate suffix (`/1`, `.2`, `_1`, ...). Illumina's `@NAME 1:N:0:...` and
/// `@NAME 2:N:0:...` both give `NAME`, as do the older `@NAME/1` and `@NAME/2`.
pub fn mate_name(header: &str) -> &str {
    let h = header.strip_prefix('@').unwrap_or(header);
    let first = h
        .split(|c: char| c.is_ascii_whitespace())
        .next()
        .unwrap_or("");
    let b = first.as_bytes();
    if b.len() >= 3
        && b[b.len() - 1].is_ascii_digit()
        && matches!(b[b.len() - 2], b'/' | b'.' | b'_')
    {
        &first[..first.len() - 2]
    } else {
        first
    }
}

/// Watches the mates of one pair of FASTQ files and warns (once) when two records read together
/// do not have the same read name: a sign that the files are not actually paired, or are not in
/// the same order. Safe to share between the worker threads processing the pair.
pub struct MateNameCheck {
    warned: std::sync::atomic::AtomicBool,
    file1: String,
    file2: String,
}

impl MateNameCheck {
    pub fn new(file1: &std::path::Path, file2: &std::path::Path) -> Self {
        MateNameCheck {
            warned: std::sync::atomic::AtomicBool::new(false),
            file1: file1.display().to_string(),
            file2: file2.display().to_string(),
        }
    }

    pub fn check(&self, header1: &str, header2: &str) {
        use std::sync::atomic::Ordering;
        if self.warned.load(Ordering::Relaxed) || mate_name(header1) == mate_name(header2) {
            return;
        }
        if !self.warned.swap(true, Ordering::Relaxed) {
            crate::output::warn(
                crate::output::current_line(),
                &format!(
                    "The paired-end FastQ files '{}' and '{}' do not seem to be paired: read {} \
                     is paired with read {}, which has a different name. Check that the files \
                     are mates of each other and are in the same order (only the first such \
                     pair is reported).",
                    self.file1,
                    self.file2,
                    header1.trim_end(),
                    header2.trim_end()
                ),
            );
        }
    }
}

impl FastQEncoding {
    pub fn offset(self) -> i32 {
        match self {
            FastQEncoding::Sanger => 33,
            FastQEncoding::Solexa => 64,
        }
    }

    /// Human-readable name, matching `encodingName` (used in the qcstats TSV).
    pub fn name(self) -> &'static str {
        match self {
            FastQEncoding::Sanger => "Sanger (33 offset)",
            FastQEncoding::Solexa => "Solexa (64 offset)",
        }
    }
}

/// Per-file FASTQ statistics, mirroring the relevant fields of `FQStatistics` plus the derived
/// `gcFraction`/`nonATCGFrac`/`nBasepairs`.
#[derive(Clone, Debug, PartialEq)]
pub struct FastQStats {
    pub n_seq: i64,
    pub min_len: i64,
    pub max_len: i64,
    /// Base counts: (A, C, G, T, other), each case-insensitive.
    pub bp: (i64, i64, i64, i64, i64),
    /// Per-position quality statistics `(mean, median, lower_quartile, upper_quartile)`, one
    /// tuple per base position (mirrors `qualityPercentiles` in `Data/FastQ.hs`).
    pub qual_percentiles: Vec<(i64, i64, i64, i64)>,
}

/// Quality-value offset for the per-position quality histograms (mirrors Haskell's
/// `minQualityValue`): quality `q` is counted at histogram index `q - MIN_QUALITY_VALUE`.
const MIN_QUALITY_VALUE: i64 = -5;

/// Width of each per-position quality histogram (mirrors the 256-wide `VU.Vector Int`).
const QUAL_HIST_WIDTH: usize = 256;

/// A per-position quality histogram: for each base position a 256-wide count vector indexed by
/// `q - MIN_QUALITY_VALUE` (mirrors `qualCounts :: [VU.Vector Int]`).
type QualCounts = Vec<[i64; QUAL_HIST_WIDTH]>;

/// Fold a read's decoded qualities into the per-position histograms, growing them as needed
/// (mirrors the `update` inner loop of `fqStatsC`).
fn accumulate_qualities(qual_counts: &mut QualCounts, qualities: &[i8]) {
    if qual_counts.len() < qualities.len() {
        qual_counts.resize(qualities.len(), [0; QUAL_HIST_WIDTH]);
    }
    for (hist, &q) in qual_counts.iter_mut().zip(qualities) {
        let idx = (q as i64 - MIN_QUALITY_VALUE) as usize;
        hist[idx] += 1;
    }
}

/// Base class used by [`FastQStatsAcc::update`]: 0..=3 for `a`/`c`/`g`/`t` (either case), 4 for
/// anything else.
static BASE_CLASS: [u8; 256] = {
    let mut t = [4u8; 256];
    t[b'a' as usize] = 0;
    t[b'A' as usize] = 0;
    t[b'c' as usize] = 1;
    t[b'C' as usize] = 1;
    t[b'g' as usize] = 2;
    t[b'G' as usize] = 2;
    t[b't' as usize] = 3;
    t[b'T' as usize] = 3;
    t
};

/// Per-position `(mean, median, lower_quartile, upper_quartile)` quality, a faithful port of
/// `qualityPercentiles`. Each output is offset by `MIN_QUALITY_VALUE`, matching Haskell.
fn quality_percentiles(qual_counts: &QualCounts) -> Vec<(i64, i64, i64, i64)> {
    qual_counts.iter().map(position_stats).collect()
}

fn position_stats(qs: &[i64; QUAL_HIST_WIDTH]) -> (i64, i64, i64, i64) {
    let elem_total: i64 = qs.iter().sum();
    // bpSum = Σ i * qs[i]; mean uses Haskell's integer `div` (floor, both operands ≥ 0).
    let bp_sum: i64 = qs.iter().enumerate().map(|(i, &q)| i as i64 * q).sum();
    let mean = bp_sum / elem_total + MIN_QUALITY_VALUE;
    // The index of the first inclusive prefix-sum reaching `ceil(elemTotal * perc)`.
    let percentile = |perc: f64| -> i64 {
        let lim = (elem_total as f64 * perc).ceil() as i64;
        let mut acc = 0i64;
        for (i, &q) in qs.iter().enumerate() {
            acc += q;
            if acc >= lim {
                return i as i64 + MIN_QUALITY_VALUE;
            }
        }
        unreachable!("ERROR: Logical impossibility in calcPercentile function")
    };
    (mean, percentile(0.50), percentile(0.25), percentile(0.75))
}

impl FastQStats {
    pub fn num_basepairs(&self) -> i64 {
        let (a, c, g, t, o) = self.bp;
        a + c + g + t + o
    }

    /// GC fraction over A/C/G/T only (mirrors `gcFraction`).
    pub fn gc_fraction(&self) -> f64 {
        let (a, c, g, t, _) = self.bp;
        (c + g) as f64 / (a + c + g + t) as f64
    }

    /// Fraction of non-ATCG bases over all bases (mirrors `nonATCGFrac`).
    pub fn non_atcg_fraction(&self) -> f64 {
        let (a, c, g, t, o) = self.bp;
        o as f64 / (a + c + t + g + o) as f64
    }
}

/// Compute FASTQ statistics from decoded reads (mirrors `fqStatsC`). For an empty input the
/// sequence-length range is `(maxBound, 0)` as in the Haskell code.
pub fn stats_from_reads(reads: &[ShortRead]) -> FastQStats {
    let (mut a, mut c, mut g, mut t, mut o) = (0i64, 0i64, 0i64, 0i64, 0i64);
    let mut min_len = i64::MAX;
    let mut max_len = 0i64;
    let mut qual_counts: QualCounts = Vec::new();
    for r in reads {
        let len = r.sequence.len() as i64;
        min_len = min_len.min(len);
        max_len = max_len.max(len);
        for &b in r.sequence.as_bytes() {
            match b.to_ascii_lowercase() {
                b'a' => a += 1,
                b'c' => c += 1,
                b'g' => g += 1,
                b't' => t += 1,
                _ => o += 1,
            }
        }
        accumulate_qualities(&mut qual_counts, &r.qualities);
    }
    FastQStats {
        n_seq: reads.len() as i64,
        min_len,
        max_len,
        bp: (a, c, g, t, o),
        qual_percentiles: quality_percentiles(&qual_counts),
    }
}

impl ShortRead {
    pub fn new(header: &str, sequence: &str, qualities: Vec<i8>) -> Self {
        ShortRead {
            header: header.into(),
            sequence: sequence.into(),
            qualities,
        }
    }

    pub fn len(&self) -> usize {
        self.sequence.len()
    }

    pub fn is_empty(&self) -> bool {
        self.sequence.is_empty()
    }

    /// Slice `n` bases starting at `s` (mirrors `srSlice`).
    pub fn slice(&self, s: usize, n: usize) -> ShortRead {
        ShortRead {
            header: self.header.clone(),
            sequence: self.sequence[s..s + n].to_string(),
            qualities: self.qualities[s..s + n].to_vec(),
        }
    }

    /// Mean quality value (mirrors the `avg_quality` method).
    pub fn avg_quality(&self) -> f64 {
        let sum: i64 = self.qualities.iter().map(|&q| q as i64).sum();
        sum as f64 / self.qualities.len() as f64
    }

    /// Fraction of bases with quality at least `minq` (mirrors `fraction_at_least`).
    pub fn fraction_at_least(&self, minq: i64) -> f64 {
        let n = self.qualities.iter().filter(|&&q| q as i64 >= minq).count();
        n as f64 / self.qualities.len() as f64
    }

    /// Set the quality to 0 at every `N`/`n` base (mirrors `n_to_zero_quality`).
    pub fn n_to_zero_quality(&self) -> ShortRead {
        let bytes = self.sequence.as_bytes();
        let qualities = self
            .qualities
            .iter()
            .enumerate()
            .map(|(i, &q)| {
                if bytes[i] == b'N' || bytes[i] == b'n' {
                    0
                } else {
                    q
                }
            })
            .collect();
        ShortRead {
            header: self.header.clone(),
            sequence: self.sequence.clone(),
            qualities,
        }
    }
}

/// Encode a read as a 4-line FASTQ record (mirrors `fqEncode`).
pub fn fq_encode(enc: FastQEncoding, sr: &ShortRead) -> String {
    let offset = enc.offset();
    let quals: String = sr
        .qualities
        .iter()
        .map(|&q| (q as i32 + offset) as u8 as char)
        .collect();
    format!("{}\n{}\n+\n{}\n", sr.header, sr.sequence, quals)
}

/// Append the FASTQ encoding of `sr` to `out`; byte-identical to [`fq_encode`] but without the
/// intermediate allocations (used on the hot path of `preprocess`).
pub fn fq_encode_into(enc: FastQEncoding, sr: &ShortRead, out: &mut Vec<u8>) {
    let offset = enc.offset();
    out.reserve(sr.header.len() + sr.sequence.len() + sr.qualities.len() + 4);
    out.extend_from_slice(sr.header.as_bytes());
    out.push(b'\n');
    out.extend_from_slice(sr.sequence.as_bytes());
    out.extend_from_slice(b"\n+\n");
    for &q in &sr.qualities {
        let b = (q as i32 + offset) as u8;
        if b.is_ascii() {
            out.push(b);
        } else {
            // `fq_encode` goes through `char`, so a non-ASCII value becomes its UTF-8 encoding.
            let mut buf = [0u8; 4];
            out.extend_from_slice((b as char).encode_utf8(&mut buf).as_bytes());
        }
    }
    out.push(b'\n');
}

/// Highest valid quality byte (`~`); FASTQ qualities are printable ASCII.
const MAX_QUALITY_BYTE: u8 = b'~';

/// Lowest valid quality byte for an encoding: printable (`!`) and decoding to a quality no lower
/// than [`MIN_QUALITY_VALUE`] (so `;` for Solexa, whose lowest quality is -5).
fn min_quality_byte(enc: FastQEncoding) -> u8 {
    (enc.offset() + MIN_QUALITY_VALUE as i32).max(b'!' as i32) as u8
}

/// A line quoted for an error message, truncated so a binary or very long line stays readable.
fn quote_line(line: &str) -> String {
    const MAX: usize = 60;
    match line.char_indices().nth(MAX) {
        Some((ix, _)) => format!("{:?}...", &line[..ix]),
        None => format!("{line:?}"),
    }
}

fn malformed_record(header: &str, msg: String) -> NgError {
    NgError::new(
        NgErrorType::DataError,
        format!("Malformed FastQ record {}: {msg}", quote_line(header)),
    )
}

/// Add the name of the FastQ file to a data error (which is raised while parsing a stream, and so
/// does not know which file it came from). Other errors (e.g. IO errors, which already name the
/// file) are returned unchanged.
pub fn in_file(path: impl AsRef<std::path::Path>) -> impl Fn(NgError) -> NgError {
    let path = path.as_ref().display().to_string();
    move |e: NgError| {
        if e.kind != NgErrorType::DataError || e.message.starts_with("In FastQ file '") {
            return e;
        }
        NgError::new(e.kind, format!("In FastQ file '{path}': {}", e.message))
    }
}

/// Validate and decode one 4-line FASTQ record. This is shared by every decoder ([`fq_decode`],
/// [`FastqReader`] and [`RawFastqRecords`]) so they accept and reject exactly the same input:
/// the header must start with `@`, the separator with `+`, the sequence must be printable ASCII
/// of the same length as the quality line, and every quality byte must be valid for `enc`.
fn decode_record(
    enc: FastQEncoding,
    header: &str,
    rseq: &str,
    plus: &str,
    rqs: &str,
) -> NgResult<ShortRead> {
    if !header.starts_with('@') {
        return Err(malformed_record(
            header,
            "header line does not start with '@'".to_string(),
        ));
    }
    if !plus.starts_with('+') {
        return Err(malformed_record(
            header,
            format!(
                "separator line {} does not start with '+'",
                quote_line(plus)
            ),
        ));
    }
    if rseq.len() != rqs.len() {
        return Err(NgError::new(
            NgErrorType::DataError,
            format!(
                "Length of quality line is not the same as sequence (in FastQ record {})",
                quote_line(header)
            ),
        ));
    }
    if let Some(&b) = rseq.as_bytes().iter().find(|b| !b.is_ascii_graphic()) {
        return Err(malformed_record(
            header,
            format!("sequence contains invalid character {:?}", b as char),
        ));
    }
    let qb = rqs.as_bytes();
    let (lo, hi) = qb
        .iter()
        .fold((u8::MAX, u8::MIN), |(lo, hi), &b| (lo.min(b), hi.max(b)));
    let min_byte = min_quality_byte(enc);
    if !qb.is_empty() && (lo < min_byte || hi > MAX_QUALITY_BYTE) {
        let bad = *qb
            .iter()
            .find(|&&b| b < min_byte || b > MAX_QUALITY_BYTE)
            .unwrap();
        return Err(malformed_record(
            header,
            format!(
                "quality character {:?} (byte {bad}) is outside the valid range {:?} to {:?} for \
                 the {} encoding",
                bad as char,
                min_byte as char,
                MAX_QUALITY_BYTE as char,
                enc.name()
            ),
        ));
    }
    let offset = enc.offset();
    let qualities = qb.iter().map(|&b| (b as i32 - offset) as i8).collect();
    Ok(ShortRead::new(header, rseq, qualities))
}

/// Decode FASTQ text into reads (mirrors `fqDecodeVector`/`fqDecodeC`).
pub fn fq_decode(enc: FastQEncoding, text: &str) -> NgResult<Vec<ShortRead>> {
    let lines: Vec<&str> = text.lines().collect();
    if lines.len() % 4 != 0 {
        return Err(NgError::new(
            crate::errors::NgErrorType::DataError,
            "Number of input lines in FastQ file is not a multiple of 4",
        ));
    }
    let mut out = Vec::with_capacity(lines.len() / 4);
    for chunk in lines.chunks(4) {
        out.push(decode_record(enc, chunk[0], chunk[1], chunk[2], chunk[3])?);
    }
    Ok(out)
}

/// Read one line, returning `None` at clean EOF. Strips a trailing `\n` then `\r`, matching
/// both `str::lines()` and Haskell's `lineWindowsTerminated` (so `\r\n` inputs decode the same
/// as `\n`). Reading into a `String` requires valid UTF-8, as the whole-file path did.
fn read_norm_line<R: BufRead>(reader: &mut R) -> NgResult<Option<String>> {
    let mut s = String::new();
    let n = reader.read_line(&mut s).map_err(|e| {
        NgError::new(
            NgErrorType::DataError,
            format!(
                "Could not read FastQ input: {e}{}",
                crate::compression::corrupt_hint(&e)
            ),
        )
    })?;
    if n == 0 {
        return Ok(None);
    }
    if s.ends_with('\n') {
        s.pop();
        if s.ends_with('\r') {
            s.pop();
        }
    }
    Ok(Some(s))
}

/// A lazy, bounded-memory iterator over the FASTQ records of a reader (mirrors a streaming
/// `fqDecodeC`). Reads four lines per record. When fully consumed it reproduces `fq_decode`'s
/// validation: a clean EOF at a record boundary ends the iterator, 1–3 leftover lines yield the
/// "not a multiple of 4" error, and each record is validated as in the whole-file decoder.
pub struct FastqReader<R: BufRead> {
    reader: R,
    enc: FastQEncoding,
}

pub fn fastq_records<R: BufRead>(reader: R, enc: FastQEncoding) -> FastqReader<R> {
    FastqReader { reader, enc }
}

impl<R: BufRead> Iterator for FastqReader<R> {
    type Item = NgResult<ShortRead>;

    fn next(&mut self) -> Option<NgResult<ShortRead>> {
        let not_mult4 = || {
            NgError::new(
                NgErrorType::DataError,
                "Number of input lines in FastQ file is not a multiple of 4",
            )
        };
        // Line 0 (header): clean EOF here ends the stream.
        let header = match read_norm_line(&mut self.reader) {
            Ok(Some(l)) => l,
            Ok(None) => return None,
            Err(e) => return Some(Err(e)),
        };
        // Lines 1..=3: EOF before completing the record is a non-multiple-of-4 error.
        let mut next_line = || match read_norm_line(&mut self.reader) {
            Ok(Some(l)) => Ok(l),
            Ok(None) => Err(not_mult4()),
            Err(e) => Err(e),
        };
        let rseq = match next_line() {
            Ok(l) => l,
            Err(e) => return Some(Err(e)),
        };
        let plus = match next_line() {
            Ok(l) => l,
            Err(e) => return Some(Err(e)),
        };
        let rqs = match next_line() {
            Ok(l) => l,
            Err(e) => return Some(Err(e)),
        };
        Some(decode_record(self.enc, &header, &rseq, &plus, &rqs))
    }
}

/// A block of up to `n` consecutive raw (undecoded) FASTQ lines, as cut by [`RawFastqChunks`].
///
/// Splitting the input into raw blocks is cheap (a newline scan, no per-line allocation), so it can
/// run on a single thread while the expensive part — decoding the records with
/// [`RawFastqChunk::records`] — is done in parallel on worker threads.
#[derive(Debug, Default)]
pub struct RawFastqChunk {
    data: Vec<u8>,
    n_lines: usize,
}

impl RawFastqChunk {
    /// Number of lines in the block (a multiple of 4 except, possibly, for the last block).
    pub fn n_lines(&self) -> usize {
        self.n_lines
    }

    /// Lazily decode the records of this block. Validation mirrors [`FastqReader`] exactly (same
    /// errors, in the same order): each line must be UTF-8, a trailing partial record yields the
    /// "not a multiple of 4" error and a sequence/quality length mismatch the usual error.
    pub fn records(&self, enc: FastQEncoding) -> RawFastqRecords<'_> {
        RawFastqRecords {
            data: &self.data,
            lines_left: self.n_lines,
            enc,
        }
    }
}

/// Cuts a FASTQ stream into [`RawFastqChunk`]s of `records_per_chunk` records (`4 *
/// records_per_chunk` lines; the final chunk may be shorter). I/O errors are reported with the
/// same message as [`FastqReader`]; all record-level validation is deferred to
/// [`RawFastqChunk::records`].
pub struct RawFastqChunks<R: BufRead> {
    reader: R,
    lines_per_chunk: usize,
    capacity_hint: usize,
    done: bool,
}

pub fn raw_fastq_chunks<R: BufRead>(reader: R, records_per_chunk: usize) -> RawFastqChunks<R> {
    RawFastqChunks {
        reader,
        lines_per_chunk: 4 * records_per_chunk.max(1),
        capacity_hint: 0,
        done: false,
    }
}

impl<R: BufRead> Iterator for RawFastqChunks<R> {
    type Item = NgResult<RawFastqChunk>;

    fn next(&mut self) -> Option<NgResult<RawFastqChunk>> {
        if self.done {
            return None;
        }
        let mut data = Vec::with_capacity(self.capacity_hint);
        let mut n_lines = 0;
        while n_lines < self.lines_per_chunk {
            match self.reader.read_until(b'\n', &mut data) {
                Ok(0) => {
                    self.done = true;
                    break;
                }
                Ok(_) => n_lines += 1,
                Err(e) => {
                    self.done = true;
                    return Some(Err(NgError::new(
                        NgErrorType::DataError,
                        format!(
                            "Could not read FastQ input: {e}{}",
                            crate::compression::corrupt_hint(&e)
                        ),
                    )));
                }
            }
        }
        if n_lines == 0 {
            return None;
        }
        // Blocks are of similar size, so size the next buffer like this one (plus some slack) to
        // avoid regrowing it line by line.
        self.capacity_hint = data.len() + data.len() / 8;
        Some(Ok(RawFastqChunk { data, n_lines }))
    }
}

/// Iterator over the records of a [`RawFastqChunk`] (see [`RawFastqChunk::records`]).
pub struct RawFastqRecords<'a> {
    data: &'a [u8],
    lines_left: usize,
    enc: FastQEncoding,
}

impl<'a> RawFastqRecords<'a> {
    /// Next line (without its `\n` / `\r\n` terminator), validated as UTF-8 like `read_line`.
    fn line(&mut self) -> NgResult<&'a str> {
        let data = self.data;
        let (mut line, rest) = match memchr::memchr(b'\n', data) {
            Some(i) => (&data[..i], &data[i + 1..]),
            None => (data, &data[data.len()..]),
        };
        self.data = rest;
        self.lines_left -= 1;
        if let [head @ .., b'\r'] = line {
            line = head;
        }
        std::str::from_utf8(line).map_err(|_| {
            NgError::new(
                NgErrorType::DataError,
                "Could not read FastQ input: stream did not contain valid UTF-8",
            )
        })
    }
}

impl Iterator for RawFastqRecords<'_> {
    type Item = NgResult<ShortRead>;

    fn next(&mut self) -> Option<NgResult<ShortRead>> {
        if self.lines_left == 0 {
            return None;
        }
        let complete = self.lines_left >= 4;
        let mut lines = [""; 4];
        for slot in lines.iter_mut().take(self.lines_left.min(4)) {
            match self.line() {
                Ok(l) => *slot = l,
                Err(e) => {
                    self.lines_left = 0;
                    return Some(Err(e));
                }
            }
        }
        if !complete {
            self.lines_left = 0;
            return Some(Err(NgError::new(
                NgErrorType::DataError,
                "Number of input lines in FastQ file is not a multiple of 4",
            )));
        }
        let [header, rseq, plus, rqs] = lines;
        let rec = decode_record(self.enc, header, rseq, plus, rqs);
        if rec.is_err() {
            self.lines_left = 0;
        }
        Some(rec)
    }
}

/// Incremental version of [`stats_from_reads`]: fold reads one at a time so QC statistics can
/// be collected during a single streaming pass. The reads are already decoded with the file's
/// detected encoding, so the per-position quality histograms (`qual_counts`) match Haskell's
/// `qualCounts`. `finish` on an empty accumulator yields `(min_len, max_len) =
/// (i64::MAX, 0)`, exactly as `stats_from_reads(&[])`.
#[derive(Clone, Debug)]
pub struct FastQStatsAcc {
    n_seq: i64,
    min_len: i64,
    max_len: i64,
    a: i64,
    c: i64,
    g: i64,
    t: i64,
    o: i64,
    qual_counts: QualCounts,
}

impl Default for FastQStatsAcc {
    fn default() -> Self {
        Self::new()
    }
}

impl FastQStatsAcc {
    pub fn new() -> Self {
        FastQStatsAcc {
            n_seq: 0,
            min_len: i64::MAX,
            max_len: 0,
            a: 0,
            c: 0,
            g: 0,
            t: 0,
            o: 0,
            qual_counts: Vec::new(),
        }
    }

    /// Number of reads folded so far (used by `preprocess` to decide the result shape).
    pub fn n_seq(&self) -> i64 {
        self.n_seq
    }

    pub fn update(&mut self, sr: &ShortRead) {
        let len = sr.sequence.len() as i64;
        self.min_len = self.min_len.min(len);
        self.max_len = self.max_len.max(len);
        self.n_seq += 1;
        // Table lookup instead of a `match`: bases come in effectively random order, so a branch
        // per base is mispredicted constantly (this is on the per-read hot path of `preprocess`).
        let mut counts = [0i64; 5];
        for &b in sr.sequence.as_bytes() {
            counts[BASE_CLASS[b as usize] as usize] += 1;
        }
        self.a += counts[0];
        self.c += counts[1];
        self.g += counts[2];
        self.t += counts[3];
        self.o += counts[4];
        accumulate_qualities(&mut self.qual_counts, &sr.qualities);
    }

    /// Fold another accumulator into this one. Every field is a commutative/associative
    /// reduction (sum, min, max), so merging per-block accumulators in input order yields a
    /// result identical to a single serial fold — which keeps `preprocess`'s QC stats
    /// byte-identical when the work is parallelised.
    pub fn merge(&mut self, other: &FastQStatsAcc) {
        self.n_seq += other.n_seq;
        self.min_len = self.min_len.min(other.min_len);
        self.max_len = self.max_len.max(other.max_len);
        self.a += other.a;
        self.c += other.c;
        self.g += other.g;
        self.t += other.t;
        self.o += other.o;
        if self.qual_counts.len() < other.qual_counts.len() {
            self.qual_counts
                .resize(other.qual_counts.len(), [0; QUAL_HIST_WIDTH]);
        }
        for (dst, src) in self.qual_counts.iter_mut().zip(other.qual_counts.iter()) {
            for i in 0..QUAL_HIST_WIDTH {
                dst[i] += src[i];
            }
        }
    }

    pub fn finish(&self) -> FastQStats {
        FastQStats {
            n_seq: self.n_seq,
            min_len: self.min_len,
            max_len: self.max_len,
            bp: (self.a, self.c, self.g, self.t, self.o),
            qual_percentiles: quality_percentiles(&self.qual_counts),
        }
    }
}

/// Streaming version of [`detect_encoding`]: scan only as far as needed to decide. Mirrors
/// `detect_encoding`'s asymmetry with `fq_decode` — a trailing partial (`<4`-line) record is
/// silently ignored rather than an error.
pub fn detect_encoding_stream<R: BufRead>(mut reader: R) -> NgResult<FastQEncoding> {
    let mut minv: u8 = 255;
    let mut maxv: u8 = 0;
    let mut first = true;
    loop {
        // A record needs all four lines; a short tail just ends the scan (no error).
        match read_norm_line(&mut reader)? {
            None => break,
            Some(h) if first && h.starts_with('>') => {
                return Err(NgError::new(
                    NgErrorType::DataError,
                    "The file starts with '>', so it looks like a FASTA file, but a FastQ file \
                     (with quality scores) was expected.",
                ))
            }
            Some(_) => first = false,
        }
        if read_norm_line(&mut reader)?.is_none() {
            break;
        }
        if read_norm_line(&mut reader)?.is_none() {
            break;
        }
        let qs = match read_norm_line(&mut reader)? {
            Some(l) => l,
            None => break,
        };
        let qs = qs.as_bytes();
        if qs.is_empty() {
            continue;
        }
        minv = minv.min(*qs.iter().min().unwrap());
        maxv = maxv.max(*qs.iter().max().unwrap());
        if minv < 33 {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!("No known encodings with chars < 33 (Yours was {minv})."),
            ));
        }
        if minv < min_quality_byte(FastQEncoding::Solexa) {
            return Ok(FastQEncoding::Sanger);
        }
        if maxv >= 33 + 45 {
            return Ok(FastQEncoding::Solexa);
        }
    }
    Ok(FastQEncoding::Sanger)
}

/// Guess the FASTQ quality encoding from the quality lines, mirroring `encodingFor`
/// (Interpretation/FastQ.hs). Scans 4-line records tracking the min/max quality byte:
/// any byte `< 33` is an error; a min byte `< 59` means Sanger (a lower byte
/// would decode to a Solexa quality below -5); a max byte `>= 78` means
/// Solexa; otherwise the heuristic is inconclusive and defaults to Sanger.
pub fn detect_encoding(text: &str) -> NgResult<FastQEncoding> {
    let lines: Vec<&str> = text.lines().collect();
    let mut minv: u8 = 255;
    let mut maxv: u8 = 0;
    for chunk in lines.chunks(4) {
        if chunk.len() < 4 {
            break;
        }
        let qs = chunk[3].as_bytes();
        if qs.is_empty() {
            continue;
        }
        minv = minv.min(*qs.iter().min().unwrap());
        maxv = maxv.max(*qs.iter().max().unwrap());
        if minv < 33 {
            return Err(NgError::new(
                crate::errors::NgErrorType::DataError,
                format!("No known encodings with chars < 33 (Yours was {minv})."),
            ));
        }
        if minv < min_quality_byte(FastQEncoding::Solexa) {
            return Ok(FastQEncoding::Sanger);
        }
        if maxv >= 33 + 45 {
            return Ok(FastQEncoding::Solexa);
        }
    }
    // Empty or inconclusive: default to Sanger (33 offset).
    Ok(FastQEncoding::Sanger)
}

/// Whether two paired-end headers refer to the same fragment (mirrors `compatibleHeader`).
pub fn compatible_header(h1: &str, h2: &str) -> bool {
    if h1 == h2 {
        return true;
    }
    if h1.len() != h2.len() {
        return false;
    }
    match (h1.strip_suffix("/1"), h2.strip_suffix("/2")) {
        (Some(a), Some(b)) => a == b,
        _ => false,
    }
}

// --- trimming -------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EndstrimEnds {
    Both,
    Three,
    Five,
}

/// Index and size of the longest run of consecutive bases at or above `cutoff`
/// (mirrors `subtrimPos`).
pub fn subtrim_pos(quality: &[i8], cutoff: i8) -> (usize, usize) {
    // S4 i s n_i n_s
    let (mut i, mut s, mut n_i, mut n_s) = (0usize, 0usize, 0usize, 0usize);
    for &q in quality {
        if q < cutoff {
            n_i = n_s + n_i + 1;
            n_s = 0;
        } else if n_s + 1 > s {
            i = n_i;
            s = n_s + 1;
            n_s += 1;
        } else {
            n_s += 1;
        }
    }
    (i, s)
}

/// Trim low-quality bases from the ends (mirrors `endstrimPos`).
pub fn endstrim_pos(method: EndstrimEnds, quality: &[i8], cutoff: i8) -> (usize, usize) {
    let do5 = matches!(method, EndstrimEnds::Five | EndstrimEnds::Both);
    let do3 = matches!(method, EndstrimEnds::Three | EndstrimEnds::Both);
    let len = quality.len();
    let start = if do5 {
        quality.iter().position(|&q| q >= cutoff).unwrap_or(len)
    } else {
        0
    };
    let sliced = &quality[start..];
    let trimmed = if do3 {
        let mut n = sliced.len();
        while n > 0 && sliced[n - 1] < cutoff {
            n -= 1;
        }
        n
    } else {
        sliced.len()
    };
    (start, trimmed)
}

/// Sliding-window smoothing then `subtrim_pos` (mirrors `smoothtrimPos`).
pub fn smoothtrim_pos(window: usize, quality: &[i8], cutoff: i8) -> (usize, usize) {
    if quality.is_empty() {
        return (0, 0);
    }
    let q_head = quality[0];
    let q_last = quality[quality.len() - 1];

    // Pad both ends by repeating the edge values so each position can be averaged over the
    // full window. With an even window the left pad is one smaller than the right.
    let pad = window - 1;
    let left_pad = pad / 2;
    let right_pad = pad - left_pad;

    let mut quals: Vec<i8> = Vec::with_capacity(left_pad + quality.len() + right_pad);
    quals.resize(left_pad, q_head);
    quals.extend_from_slice(quality);
    quals.resize(quals.len() + right_pad, q_last);

    let smoothed: Vec<i8> = (0..quality.len())
        .map(|start| {
            let sum: i64 = quals[start..start + window].iter().map(|&q| q as i64).sum();
            round_half_even(sum as f64 / window as f64) as i8
        })
        .collect();
    subtrim_pos(&smoothed, cutoff)
}

/// Round half to even (Haskell's `round`), unlike Rust's round-half-away-from-zero.
fn round_half_even(x: f64) -> i64 {
    let floor = x.floor();
    let diff = x - floor;
    let floor_i = floor as i64;
    if diff < 0.5 {
        floor_i
    } else if diff > 0.5 {
        floor_i + 1
    } else if floor_i.rem_euclid(2) == 0 {
        floor_i
    } else {
        floor_i + 1
    }
}

pub fn substrim(cutoff: i32, sr: &ShortRead) -> ShortRead {
    let (s, n) = subtrim_pos(&sr.qualities, cutoff as i8);
    sr.slice(s, n)
}

pub fn endstrim(ends: EndstrimEnds, cutoff: i32, sr: &ShortRead) -> ShortRead {
    let (s, n) = endstrim_pos(ends, &sr.qualities, cutoff as i8);
    sr.slice(s, n)
}

pub fn smoothtrim(window: i32, cutoff: i32, sr: &ShortRead) -> ShortRead {
    let (s, n) = smoothtrim_pos(window as usize, &sr.qualities, cutoff as i8);
    sr.slice(s, n)
}

/// Stream reads from `reader`, keeping at most `max_copies` reads per distinct sequence and
/// writing each kept read (FASTQ-encoded with `enc`) to `out` in input order. Mirrors
/// `Interpretation/Unique.performUnique`/`filterUniqueUpTo`: Haskell splits the input into
/// hash-bucketed temp files purely to bound memory and dedups each bucket independently, but
/// since all copies of one sequence land in the same bucket the *set* of kept reads is the
/// same as this single-pass dedup (the bucket split only reorders the output, which is not
/// observable). Returns the number of reads written.
pub fn unique_reads<R: BufRead, W: std::io::Write>(
    reader: R,
    out: &mut W,
    enc: FastQEncoding,
    max_copies: usize,
) -> NgResult<usize> {
    let mut seen: std::collections::HashMap<String, usize> = std::collections::HashMap::new();
    let mut written = 0;
    for r in fastq_records(reader, enc) {
        let sr = r?;
        let count = seen.entry(sr.sequence.clone()).or_insert(0);
        if *count < max_copies {
            *count += 1;
            out.write_all(fq_encode(enc, &sr).as_bytes()).map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Error writing unique reads: {e}"),
                )
            })?;
            written += 1;
        }
    }
    Ok(written)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mate_names() {
        assert_eq!(mate_name("@r1/1"), "r1");
        assert_eq!(mate_name("@r1/2"), "r1");
        assert_eq!(mate_name("@SRR1.7.1 7 length=100"), "SRR1.7");
        assert_eq!(mate_name("@M0:1:FC:1:1:2:3 1:N:0:ACGT"), "M0:1:FC:1:1:2:3");
        assert_eq!(mate_name("@M0:1:FC:1:1:2:3 2:N:0:ACGT"), "M0:1:FC:1:1:2:3");
        assert_eq!(mate_name("@r10"), "r10");
        assert_ne!(mate_name("@r1/1"), mate_name("@a/2"));
    }

    #[test]
    fn fasta_is_not_fastq() {
        let e = detect_encoding_stream(">c1\nACGT\n>c2\nACGT\n".as_bytes()).unwrap_err();
        assert!(
            e.message.contains("looks like a FASTA file"),
            "{}",
            e.message
        );
    }

    fn reads3() -> Vec<ShortRead> {
        vec![
            ShortRead::new("@x", "acttg", vec![35, 16, 34, 34, 24]),
            ShortRead::new("@y", "catgt", vec![33, 17, 25, 37, 18]),
            ShortRead::new("@z", "ccggg", vec![32, 16, 20, 32, 17]),
        ]
    }

    fn encode_recover(enc: FastQEncoding) -> NgResult<Vec<ShortRead>> {
        let text: String = reads3().iter().map(|r| fq_encode(enc, r)).collect();
        fq_decode(enc, &text)
    }

    #[test]
    fn unique_reads_dedup() {
        // Build an input with sequence "acttg" appearing 3 times (headers a/b/c), "catgt"
        // twice (d/e) and "ccggg" once (f).
        let enc = FastQEncoding::Sanger;
        let mk = |h: &str, s: &str| ShortRead::new(&format!("@{h}"), s, vec![35; s.len()]);
        let input: Vec<ShortRead> = vec![
            mk("a", "acttg"),
            mk("b", "acttg"),
            mk("d", "catgt"),
            mk("c", "acttg"),
            mk("e", "catgt"),
            mk("f", "ccggg"),
        ];
        let text: String = input.iter().map(|r| fq_encode(enc, r)).collect();

        let run = |max_copies: usize| -> Vec<ShortRead> {
            let mut out: Vec<u8> = Vec::new();
            let written = unique_reads(
                std::io::Cursor::new(text.clone()),
                &mut out,
                enc,
                max_copies,
            )
            .unwrap();
            let recovered = fq_decode(enc, std::str::from_utf8(&out).unwrap()).unwrap();
            assert_eq!(written, recovered.len());
            recovered
        };

        // max_copies=1: one of each distinct sequence, first occurrence in input order.
        let one: Vec<String> = run(1).iter().map(|r| r.header[1..].to_string()).collect();
        assert_eq!(one, vec!["a", "d", "f"]);

        // max_copies=2: up to two per sequence, in input order.
        let two: Vec<String> = run(2).iter().map(|r| r.header[1..].to_string()).collect();
        assert_eq!(two, vec!["a", "b", "d", "e", "f"]);

        // max_copies large enough keeps everything unchanged.
        let all: Vec<String> = run(10).iter().map(|r| r.header[1..].to_string()).collect();
        assert_eq!(all, vec!["a", "b", "d", "c", "e", "f"]);
    }

    #[test]
    fn parse_encode_sanger() {
        assert_eq!(encode_recover(FastQEncoding::Sanger).unwrap(), reads3());
    }

    #[test]
    fn parse_encode_solexa() {
        assert_eq!(encode_recover(FastQEncoding::Solexa).unwrap(), reads3());
    }

    #[test]
    fn detect_encoding_cases() {
        // A min byte < 59 ('#' = 35) => Sanger.
        assert_eq!(
            detect_encoding("@r\nAC\n+\n#I\n").unwrap(),
            FastQEncoding::Sanger
        );
        // min >= 59 and a max byte >= 78 ('W' = 87) => Solexa (e.g. the low_quality sample).
        assert_eq!(
            detect_encoding("@r\nGTCAGGACAAT\n+\n<=>?@ABCAWA\n").unwrap(),
            FastQEncoding::Solexa
        );
        // Inconclusive (all bytes in [58, 78)) => default Sanger.
        assert_eq!(
            detect_encoding("@r\nAC\n+\nKK\n").unwrap(),
            FastQEncoding::Sanger
        );
        // A byte < 33 (space = 32) is an error.
        assert!(detect_encoding("@r\nAC\n+\n A\n").is_err());
    }

    #[test]
    fn compatible_header_cases() {
        assert!(compatible_header(
            "@SRR4052021.40730 4073/1",
            "@SRR4052021.40730 4073/2"
        ));
        assert!(compatible_header(
            "@SRR4052021.40730 4073",
            "@SRR4052021.40730 4073"
        ));
        assert!(!compatible_header(
            "@SRR4052021.40730 4073",
            "@SRR4052021.40730 4074"
        ));
        assert!(!compatible_header(
            "@SRR4052021.40730 4073 xa",
            "@SRR4052021.40730 4073 xb"
        ));
    }

    #[test]
    fn substrim_cases() {
        assert_eq!(
            subtrim_pos(&[10, 11, 12, 123, 122, 111, 10, 11, 0], 20),
            (3, 3)
        );
        assert_eq!(subtrim_pos(&[], 20), (0, 0));
    }

    #[test]
    fn endstrim_cases() {
        assert_eq!(
            endstrim_pos(EndstrimEnds::Both, &[1, 2, 2, 2, 2, 1, 2, 2], 10).1,
            0
        );
        assert_eq!(endstrim_pos(EndstrimEnds::Both, &[9, 9, 9, 9], 10).1, 0);
        assert_eq!(
            endstrim_pos(EndstrimEnds::Both, &[10, 10, 10, 10], 10),
            (0, 4)
        );
        assert_eq!(endstrim_pos(EndstrimEnds::Both, &[9, 9, 10, 9], 10), (2, 1));
        assert_eq!(
            endstrim_pos(EndstrimEnds::Three, &[9, 9, 10, 9], 10),
            (0, 3)
        );
        assert_eq!(endstrim_pos(EndstrimEnds::Five, &[9, 9, 10, 9], 10), (2, 2));
        assert_eq!(
            endstrim_pos(EndstrimEnds::Both, &[9, 9, 10, 9, 9, 10, 9], 10),
            (2, 4)
        );
    }

    #[test]
    fn smoothtrim_cases() {
        assert_eq!(smoothtrim_pos(4, &[], 20), (0, 0));
        assert_eq!(
            smoothtrim_pos(4, &[10, 11, 12, 123, 122, 111, 10, 11, 0], 20),
            (1, 6)
        );
        assert_eq!(
            smoothtrim_pos(4, &[32, 32, 14, 32, 32, 14, 14, 2, 14, 14, 32, 32], 20),
            (0, 5)
        );
        assert_eq!(smoothtrim_pos(4, &[32, 32, 32, 1, 32, 32, 32], 20), (0, 7));
        assert_eq!(
            smoothtrim_pos(4, &[24, 2, 24, 24, 24, 24, 2, 24, 24, 24, 24, 2, 24], 20),
            (3, 1)
        );
        assert_eq!(
            smoothtrim_pos(10, &[24, 2, 24, 24, 24, 24, 2, 24, 24, 24, 24, 2, 24], 20),
            (0, 13)
        );
    }

    #[test]
    fn stats_from_reads_cases() {
        // Two reads, case-insensitive base counting, one N (non-ATCG).
        let reads = vec![
            ShortRead::new("a", "ACGT", vec![30, 30, 30, 30]),
            ShortRead::new("b", "acgN", vec![20, 20, 20, 20]),
        ];
        let st = stats_from_reads(&reads);
        assert_eq!(st.n_seq, 2);
        assert_eq!(st.min_len, 4);
        assert_eq!(st.max_len, 4);
        assert_eq!(st.bp, (2, 2, 2, 1, 1)); // A, C, G, T, other
        assert_eq!(st.num_basepairs(), 8);
        // GC over ATCG only: (C+G)/(A+C+G+T) = 4/7.
        assert_eq!(st.gc_fraction(), 4.0 / 7.0);
        // non-ATCG over all: 1/8.
        assert_eq!(st.non_atcg_fraction(), 1.0 / 8.0);
    }

    #[test]
    fn read_quality_methods() {
        // avg_quality: mean of the quality values.
        let sr = ShortRead::new("r", "ACGT", vec![10, 20, 30, 40]);
        assert_eq!(sr.avg_quality(), 25.0);
        // fraction_at_least: fraction of bases with quality >= minq.
        assert_eq!(sr.fraction_at_least(20), 0.75);
        assert_eq!(sr.fraction_at_least(100), 0.0);
        // n_to_zero_quality: zero the quality at N/n bases, leave others.
        let withn = ShortRead::new("r", "AnGN", vec![10, 20, 30, 40]);
        let z = withn.n_to_zero_quality();
        assert_eq!(z.qualities, vec![10, 0, 30, 0]);
        assert_eq!(z.sequence, "AnGN");
    }

    #[test]
    fn fastq_records_matches_fq_decode() {
        let enc = FastQEncoding::Sanger;
        let text: String = reads3().iter().map(|r| fq_encode(enc, r)).collect();
        let streamed: NgResult<Vec<ShortRead>> = fastq_records(text.as_bytes(), enc).collect();
        assert_eq!(streamed.unwrap(), fq_decode(enc, &text).unwrap());
    }

    #[test]
    fn fastq_records_missing_final_newline() {
        // Same record, with and without a trailing newline, decode identically (matches lines()).
        let enc = FastQEncoding::Sanger;
        let with_nl = "@r\nACGT\n+\nIIII\n";
        let without_nl = "@r\nACGT\n+\nIIII";
        let a: Vec<ShortRead> = fastq_records(with_nl.as_bytes(), enc)
            .collect::<NgResult<_>>()
            .unwrap();
        let b: Vec<ShortRead> = fastq_records(without_nl.as_bytes(), enc)
            .collect::<NgResult<_>>()
            .unwrap();
        assert_eq!(a, b);
        assert_eq!(a.len(), 1);
    }

    #[test]
    fn fastq_records_error_cases() {
        let enc = FastQEncoding::Sanger;
        // 1-3 leftover lines => not-a-multiple-of-4 (verbatim message).
        let partial: NgResult<Vec<ShortRead>> =
            fastq_records("@r\nACGT\n+\n".as_bytes(), enc).collect();
        let err = partial.unwrap_err();
        assert!(err
            .to_string()
            .contains("Number of input lines in FastQ file is not a multiple of 4"));
        // seq/qual length mismatch (verbatim message).
        let mismatch: NgResult<Vec<ShortRead>> =
            fastq_records("@r\nACGT\n+\nII\n".as_bytes(), enc).collect();
        assert!(mismatch
            .unwrap_err()
            .to_string()
            .contains("Length of quality line is not the same as sequence"));
    }

    #[test]
    fn fastq_records_crlf() {
        // \r\n line endings decode the same as \n (the qualities must not include \r).
        let enc = FastQEncoding::Sanger;
        let lf: Vec<ShortRead> = fastq_records("@r\nACGT\n+\nIIII\n".as_bytes(), enc)
            .collect::<NgResult<_>>()
            .unwrap();
        let crlf: Vec<ShortRead> = fastq_records("@r\r\nACGT\r\n+\r\nIIII\r\n".as_bytes(), enc)
            .collect::<NgResult<_>>()
            .unwrap();
        assert_eq!(lf, crlf);
    }

    #[test]
    fn stats_acc_matches_stats_from_reads() {
        let reads = reads3();
        let mut acc = FastQStatsAcc::new();
        for r in &reads {
            acc.update(r);
        }
        assert_eq!(acc.finish(), stats_from_reads(&reads));
        // Empty => same as stats_from_reads(&[]) (min_len = i64::MAX, max_len = 0).
        assert_eq!(FastQStatsAcc::new().finish(), stats_from_reads(&[]));
    }

    #[test]
    fn detect_encoding_stream_matches_whole_file() {
        for text in [
            "@r\nAC\n+\n#I\n",
            "@r\nGTCAGGACAAT\n+\n<=>?@ABCAWA\n",
            "@r\nAC\n+\nKK\n",
        ] {
            assert_eq!(
                detect_encoding_stream(text.as_bytes()).unwrap(),
                detect_encoding(text).unwrap()
            );
        }
        // < 33 is an error in both.
        assert!(detect_encoding_stream("@r\nAC\n+\n A\n".as_bytes()).is_err());
        // Trailing partial record is silently ignored (no error), like detect_encoding.
        assert_eq!(
            detect_encoding_stream("@r\nAC\n+\n#I\n@partial\nAC\n".as_bytes()).unwrap(),
            FastQEncoding::Sanger
        );
    }

    #[test]
    fn substrim_on_read() {
        // qualities below: keep the middle run [123,122,111] -> slice (3,3)
        let sr = ShortRead::new("r", "AAATTTCCC", vec![10, 11, 12, 123, 122, 111, 10, 11, 0]);
        let trimmed = substrim(20, &sr);
        assert_eq!(trimmed.sequence, "TTT");
        assert_eq!(trimmed.qualities, vec![123, 122, 111]);
    }

    #[test]
    fn quality_percentiles_matches_haskell() {
        // Two reads, hand-computed against `qualityPercentiles` (mean, median, lq, uq), each
        // offset by minQualityValue = -5.
        let reads = vec![
            ShortRead::new("a", "AC", vec![10, 20]),
            ShortRead::new("b", "GT", vec![30, 40]),
        ];
        // Position 0 qualities {10,30}: mean 20, median 10, lq 10, uq 30.
        // Position 1 qualities {20,40}: mean 30, median 20, lq 20, uq 40.
        let expected = vec![(20, 10, 10, 30), (30, 20, 20, 40)];
        assert_eq!(stats_from_reads(&reads).qual_percentiles, expected);

        // The streaming accumulator agrees with the batch computation, one read at a time.
        let mut acc = FastQStatsAcc::new();
        for r in &reads {
            acc.update(r);
        }
        assert_eq!(acc.finish().qual_percentiles, expected);
    }

    #[test]
    fn quality_percentiles_merge_and_uneven_lengths() {
        // Reads of different lengths: only the longer read reaches position 2.
        let left = vec![ShortRead::new("a", "ACG", vec![10, 20, 30])];
        let right = vec![ShortRead::new("b", "AC", vec![14, 24])];

        let serial = stats_from_reads(&[left[0].clone(), right[0].clone()]);

        // Merging per-block accumulators in input order matches the single serial fold.
        let mut a = FastQStatsAcc::new();
        for r in &left {
            a.update(r);
        }
        let mut b = FastQStatsAcc::new();
        for r in &right {
            b.update(r);
        }
        a.merge(&b);
        assert_eq!(a.finish().qual_percentiles, serial.qual_percentiles);

        // Empty input has no per-position statistics.
        assert!(stats_from_reads(&[]).qual_percentiles.is_empty());
    }

    /// Decode `text` both with the streaming [`FastqReader`] and through [`RawFastqChunks`] +
    /// [`RawFastqChunk::records`] (at several block sizes), returning each as a list of
    /// `Ok(read)`/`Err(message)` up to and including the first error.
    fn decode_both_ways(
        text: &[u8],
        block: usize,
    ) -> (
        Vec<Result<ShortRead, String>>,
        Vec<Result<ShortRead, String>>,
    ) {
        fn upto_err(
            it: impl Iterator<Item = NgResult<ShortRead>>,
        ) -> Vec<Result<ShortRead, String>> {
            let mut out = Vec::new();
            for r in it {
                let is_err = r.is_err();
                out.push(r.map_err(|e| e.message));
                if is_err {
                    break;
                }
            }
            out
        }
        let enc = FastQEncoding::Sanger;
        let streaming = upto_err(fastq_records(text, enc));
        let mut chunked = Vec::new();
        'outer: for chunk in raw_fastq_chunks(text, block) {
            let chunk = match chunk {
                Ok(c) => c,
                Err(e) => {
                    chunked.push(Err(e.message));
                    break;
                }
            };
            for r in upto_err(chunk.records(enc)) {
                let is_err = r.is_err();
                chunked.push(r);
                if is_err {
                    break 'outer;
                }
            }
        }
        (streaming, chunked)
    }

    #[test]
    fn raw_chunks_decode_like_streaming_reader() {
        let cases: Vec<&[u8]> = vec![
            b"",
            b"@r1\nACGT\n+\nIIII\n",
            b"@r1\nACGT\n+\nIIII", // no trailing newline
            b"@r1\r\nACGT\r\n+\r\nIIII\r\n@r2\nAC\n+\n#I\n", // CRLF + LF
            b"@r1\nACGT\n+\nIIII\n@r2\nAC\n+\n#I\n@r3\nGGG\n+\n!!!\n",
            b"@r1\nACGT\n+\nIIII\n@r2\nAC\n", // trailing partial record
            b"@r1\nACGT\n+\nIII\n@r2\nAC\n+\n#I\n", // length mismatch
            b"@r1\nACGT\n+\nIIII\n@r\xff\nAC\n+\n#I\n", // invalid UTF-8
            b"@r1\nACGT\n+\nIIII\n@r\xff\n",  // invalid UTF-8 in partial record
            b"@r1\n\n+\n\n",                  // empty read
        ];
        for text in cases {
            for block in [1, 2, 3, 4096] {
                let (streaming, chunked) = decode_both_ways(text, block);
                assert_eq!(
                    streaming,
                    chunked,
                    "input {:?}, block {block}",
                    String::from_utf8_lossy(text)
                );
            }
        }
    }

    #[test]
    fn raw_chunks_have_fixed_line_counts() {
        let mut text = Vec::new();
        for i in 0..10 {
            text.extend_from_slice(format!("@r{i}\nACGT\n+\nIIII\n").as_bytes());
        }
        let n: Vec<usize> = raw_fastq_chunks(&text[..], 4)
            .map(|c| c.unwrap().n_lines())
            .collect();
        assert_eq!(n, vec![16, 16, 8]);
    }

    #[test]
    fn fq_encode_into_matches_fq_encode() {
        let reads = vec![
            ShortRead::new("@x", "acttg", vec![35, 16, 34, 34, 24]),
            ShortRead::new("@y", "", vec![]),
            // Out-of-ASCII-range values go through `char` in `fq_encode`.
            ShortRead::new("@z", "ACG", vec![100, 120, -2]),
        ];
        for enc in [FastQEncoding::Sanger, FastQEncoding::Solexa] {
            for r in &reads {
                let mut out = Vec::new();
                fq_encode_into(enc, r, &mut out);
                assert_eq!(out, fq_encode(enc, r).into_bytes());
            }
        }
    }

    /// Decode `text` with all three decoders (whole-file, streaming and block-wise), checking that
    /// they agree, and return the whole-file result.
    fn decode_all(enc: FastQEncoding, text: &str) -> Result<Vec<ShortRead>, String> {
        let whole = fq_decode(enc, text).map_err(|e| e.message);
        let streaming: Result<Vec<_>, _> = fastq_records(text.as_bytes(), enc)
            .collect::<NgResult<_>>()
            .map_err(|e| e.message);
        let mut chunked = Vec::new();
        for chunk in raw_fastq_chunks(text.as_bytes(), 1) {
            chunked.extend(chunk.unwrap().records(enc));
        }
        let chunked: Result<Vec<_>, _> = chunked
            .into_iter()
            .collect::<NgResult<_>>()
            .map_err(|e| e.message);
        assert_eq!(whole, streaming);
        assert_eq!(whole, chunked);
        whole
    }

    #[test]
    fn malformed_records_are_rejected() {
        let sanger = FastQEncoding::Sanger;
        let solexa = FastQEncoding::Solexa;
        let err = |enc, text| decode_all(enc, text).unwrap_err();

        assert!(err(sanger, "not-a-header\nACGT\n+\nIIII\n").contains("does not start with '@'"));
        assert!(err(sanger, "@r\nACGT\nnot-a-plus\nIIII\n").contains("does not start with '+'"));
        assert!(err(sanger, "@r\nAC T\n+\nIIII\n").contains("invalid character"));
        // A non-ASCII sequence would otherwise panic when sliced by the trimming functions.
        assert!(err(sanger, "@r\nAé\n+\nIII\n").contains("invalid character"));
        // Spaces under the 64 offset decode to -32: rejected instead of panicking in QC stats.
        assert!(err(solexa, "@r\nACGT\n+\n    \n").contains("outside the valid range"));
        // ':' would decode to Solexa quality -6, below the lowest (-5).
        assert!(err(solexa, "@r\nACGT\n+\nhh:h\n").contains("outside the valid range"));
        assert!(err(sanger, "@r\nACGT\n+\nII\x7fI\n").contains("outside the valid range"));
        assert!(err(sanger, "@r\nACGT\n+\nII I\n").contains("outside the valid range"));
        // The error names the offending record.
        assert!(err(sanger, "@good\nA\n+\nI\n@bad\nA\n+\n \n").contains("\"@bad\""));

        // The extremes of each range are accepted, as is a separator that repeats the header.
        let ok = decode_all(solexa, "@r\nACGT\n+r\n;;~~\n").unwrap();
        assert_eq!(ok[0].qualities, vec![-5, -5, 62, 62]);
        let ok = decode_all(sanger, "@r\nACGT\n+\n!!~~\n").unwrap();
        assert_eq!(ok[0].qualities, vec![0, 0, 93, 93]);
        // Every quality that decodes successfully can be counted in the QC histograms.
        let mut acc = FastQStatsAcc::new();
        acc.update(&ok[0]);
        let _ = acc.finish();
    }

    #[test]
    fn encoding_detection_never_picks_an_invalid_encoding() {
        // Min byte ':' (58) would be Solexa quality -6, so the data is taken as Sanger.
        let text = "@r\nACGT\n+\n::hh\n";
        assert_eq!(detect_encoding(text).unwrap(), FastQEncoding::Sanger);
        assert_eq!(
            detect_encoding_stream(text.as_bytes()).unwrap(),
            FastQEncoding::Sanger
        );
        assert_eq!(
            detect_encoding("@r\nACGT\n+\n;;hh\n").unwrap(),
            FastQEncoding::Solexa
        );
    }
}
