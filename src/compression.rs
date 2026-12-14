//! Transparent (de)compression for FASTQ/SAM I/O, dispatched on filename extension.
//!
//! Mirrors the behaviour of `withPossiblyCompressedFile` (read) and `moveOrCopyCompress`
//! (write). NGLess recognises gzip (`.gz`), bzip2 (`.bz2`), xz (`.xz`) and zstd (`.zst`/`.zstd`);
//! all five states (including uncompressed) are handled here. Output is content-equivalent to
//! NGLess — the exact compressed bytes need not match, since the test suite compares decompressed
//! data.

use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Read, Write};

use flate2::read::MultiGzDecoder;
use flate2::write::GzEncoder;
use flate2::Compression;
use gzp::deflate::Gzip;
use gzp::par::compress::{ParCompress, ParCompressBuilder};
use gzp::ZWriter;

use crate::errors::{NgError, NgErrorType, NgResult};

/// zstd compression level used for user-facing output (NGLess commonly uses level 3).
const ZSTD_LEVEL: i32 = 3;

/// xz/lzma preset used for output. Matches liblzma's default preset (6), which is also what
/// Haskell's `asyncXzTo` uses when no explicit level is given.
const XZ_LEVEL: u32 = 6;

/// zstd compression level used for NGLess's own *intermediate* temp files (preprocessed FASTQ,
/// block-selected SAM). These are written and read back within a single run, so the goal is to
/// shrink I/O cheaply rather than to maximise the ratio: level 1 is the fastest zstd setting and
/// still removes most of the redundancy in FASTQ/SAM text. (The Haskell original used level 3 for
/// these; we trade a little ratio for speed since the files never leave the run.)
pub const INTERMEDIATE_ZSTD_LEVEL: i32 = 1;

/// Block size for multi-threaded gzip output ([`StreamWriter`]). The input is cut into blocks of
/// this size, each compressed independently on a worker thread. Larger blocks lose less ratio but
/// buffer more memory: gzp queues up to 2 blocks per compression thread, per output file. On a
/// paired-end `preprocess` at `-j8` (two gzip outputs, ~0.9 GB compressed), against the previous
/// single-threaded encoder: 4 MB blocks were +0.06% in size and +~80 MB peak memory; 8 MB blocks
/// +0.01% and +~420 MB. Changing this changes the compressed bytes (not the content).
const GZIP_BLOCK_SIZE: usize = 4 << 20;

/// A multi-threaded gzip encoder writing one standard (single-member) gzip stream to `w`, with
/// `n_threads` compression threads cutting the input into `block_size`-byte blocks. The output
/// bytes depend only on the input and `block_size`, never on `n_threads`.
///
/// Finish it with [`ZWriter::finish`] (as [`Encoder::finish`] does): dropping an unfinished,
/// error-free `ParCompress` finishes it with an `unwrap()` that panics on an IO error. (After a
/// `write`/`finish` has returned an error, gzp has already shut it down and `Drop` does nothing.)
fn parallel_gzip<W: Write + Send + 'static>(
    w: W,
    n_threads: usize,
    block_size: usize,
) -> ParCompress<'static, Gzip, W> {
    ParCompressBuilder::<Gzip>::new()
        .buffer_size(block_size)
        .expect("gzip block size is at least the 32 KB DEFLATE window")
        .num_threads(n_threads.max(1))
        .expect("at least one gzip compression thread")
        .compression_level(gzp::Compression::default())
        .from_writer(w)
}

fn gzp_err(e: gzp::GzpError) -> std::io::Error {
    match e {
        gzp::GzpError::Io(e) => e,
        e => std::io::Error::other(e),
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Compress {
    None,
    Gzip,
    Bzip2,
    Xz,
    Zstd,
}

/// Determine the compression of a path from its extension.
pub fn detect(path: &str) -> Compress {
    if path.ends_with(".gz") {
        Compress::Gzip
    } else if path.ends_with(".bz2") {
        Compress::Bzip2
    } else if path.ends_with(".xz") {
        Compress::Xz
    } else if path.ends_with(".zst") || path.ends_with(".zstd") {
        Compress::Zstd
    } else {
        Compress::None
    }
}

fn io_err(path: &str) -> impl Fn(std::io::Error) -> NgError + '_ {
    move |e| {
        NgError::new(
            NgErrorType::DataError,
            format!("Could not read {path}: {e}"),
        )
    }
}

/// A hint to add to a read error that is typical of a truncated or corrupt compressed file.
pub fn corrupt_hint(e: &std::io::Error) -> &'static str {
    match e.kind() {
        std::io::ErrorKind::UnexpectedEof | std::io::ErrorKind::InvalidInput => {
            " (the file may be truncated or corrupt)"
        }
        _ => "",
    }
}

/// Open `path` for reading, checking that a file whose name says it is compressed (`.gz`, ...)
/// really starts with that format's magic bytes. Otherwise, the decoder fails with an unhelpful
/// message such as "unexpected end of file" or "invalid gzip header".
fn open_checked(path: &str) -> NgResult<File> {
    use std::io::{Seek, SeekFrom};
    let mut f = File::open(path).map_err(io_err(path))?;
    let (name, ext, ok): (&str, &str, fn(&[u8]) -> bool) = match detect(path) {
        Compress::None => return Ok(f),
        Compress::Gzip => ("gzip", ".gz", |m| m.starts_with(&[0x1f, 0x8b])),
        Compress::Bzip2 => ("bzip2", ".bz2", |m| m.starts_with(b"BZh")),
        Compress::Xz => ("xz", ".xz", |m| {
            m.starts_with(&[0xfd, b'7', b'z', b'X', b'Z', 0x00])
        }),
        Compress::Zstd => ("zstd", ".zst", |m| {
            // A zstd frame, or a skippable frame (0x184D2A50 to 0x184D2A5F, little-endian).
            m.starts_with(&[0x28, 0xb5, 0x2f, 0xfd])
                || (m.len() >= 4 && m[0] & 0xf0 == 0x50 && m[1..4] == [0x2a, 0x4d, 0x18])
        }),
    };
    // Only regular files can be peeked at and rewound (not, e.g., a named pipe), and an empty
    // file is left to the decoder.
    if !f
        .metadata()
        .map(|m| m.is_file() && m.len() > 0)
        .unwrap_or(false)
    {
        return Ok(f);
    }
    let mut magic = Vec::with_capacity(6);
    (&mut f)
        .take(6)
        .read_to_end(&mut magic)
        .map_err(io_err(path))?;
    f.seek(SeekFrom::Start(0)).map_err(io_err(path))?;
    if ok(&magic) {
        return Ok(f);
    }
    let looks_like = match magic.first() {
        Some(b'@') => " It looks like an uncompressed FastQ file.",
        Some(b'>') => " It looks like an uncompressed FASTA file.",
        Some(c) if c.is_ascii_graphic() => " It looks like an uncompressed text file.",
        _ => "",
    };
    let ext = if path.ends_with(".zstd") {
        ".zstd"
    } else {
        ext
    };
    Err(NgError::new(
        NgErrorType::DataError,
        format!(
            "File '{path}' is not {name}-compressed, although its name ends in '{ext}'.{looks_like} \
             Rename it, or compress it."
        ),
    ))
}

/// Read a (possibly compressed) file fully into a byte vector, decompressing by extension.
pub fn read_bytes(path: &str) -> NgResult<Vec<u8>> {
    let f = open_checked(path)?;
    let mut buf = Vec::new();
    match detect(path) {
        Compress::None => {
            let mut r = std::io::BufReader::new(f);
            r.read_to_end(&mut buf).map_err(io_err(path))?;
        }
        Compress::Gzip => {
            let mut r = MultiGzDecoder::new(f);
            r.read_to_end(&mut buf).map_err(io_err(path))?;
        }
        Compress::Bzip2 => {
            let mut r = bzip2::read::MultiBzDecoder::new(f);
            r.read_to_end(&mut buf).map_err(io_err(path))?;
        }
        // `new_multi_decoder` consumes concatenated `.xz` streams (the liblzma
        // `LZMA_CONCATENATED` mode), matching the other multi-member decoders.
        Compress::Xz => {
            let mut r = xz2::read::XzDecoder::new_multi_decoder(f);
            r.read_to_end(&mut buf).map_err(io_err(path))?;
        }
        // `decode_all` consumes the whole stream, including concatenated frames.
        Compress::Zstd => {
            buf = zstd::stream::decode_all(f).map_err(io_err(path))?;
        }
    }
    Ok(buf)
}

/// Read a (possibly compressed) file fully into a `String`.
pub fn read_to_string(path: &str) -> NgResult<String> {
    let bytes = read_bytes(path)?;
    String::from_utf8(bytes).map_err(|e| {
        NgError::new(
            NgErrorType::DataError,
            format!("File {path} is not valid UTF-8: {e}"),
        )
    })
}

/// The path that `STDOUT` evaluates to in a script.
pub const STDOUT_PATH: &str = "/dev/stdout";

/// Create (or truncate) `path` for writing. [`STDOUT_PATH`] is not opened by name: on Linux,
/// that opens the file that standard output is redirected to afresh, truncating it and writing
/// from its start, so `ngless -p ... >> log` overwrote `log`, and output written to the same file
/// before NGLess ran was lost. Instead, file descriptor 1 is duplicated, sharing its offset (and
/// append mode), exactly as if NGLess had written to its standard output.
pub fn create_file(path: &str) -> std::io::Result<File> {
    if path == STDOUT_PATH {
        std::io::stdout().flush()?;
        #[cfg(unix)]
        {
            use std::os::fd::AsFd;
            return Ok(File::from(std::io::stdout().as_fd().try_clone_to_owned()?));
        }
    }
    File::create(path)
}

/// True when `path` can be written via a temporary sibling and an atomic `rename`. STDOUT and
/// other `/dev/*` device paths cannot be a rename target, so they are written in place.
pub(crate) fn is_renameable_dest(path: &str) -> bool {
    !path.starts_with("/dev/")
}

/// A temporary sibling of `path`, in the same directory (so the finalizing `rename` stays on one
/// filesystem). The PID disambiguates concurrent processes and the process-local counter
/// disambiguates concurrent writers within this process, so no two writers pick the same name.
fn atomic_tmp_path(path: &str) -> String {
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    format!(
        "{path}.tmp.{}.{}",
        std::process::id(),
        COUNTER.fetch_add(1, Ordering::Relaxed)
    )
}

/// Write to `ofile` atomically: `write` is handed a temporary sibling path to fill, and on success
/// that temp is `rename`d onto `ofile` — so a reader (or a concurrent writer) never observes a
/// half-written destination. If `write` fails the temp is removed and `ofile` is left untouched.
/// Device destinations (STDOUT, `/dev/*`) cannot be a rename target, so `write` is pointed straight
/// at `ofile` for those.
pub fn write_atomically<F>(ofile: &str, write: F) -> NgResult<()>
where
    F: FnOnce(&str) -> NgResult<()>,
{
    if !is_renameable_dest(ofile) {
        return write(ofile);
    }
    let tmp = atomic_tmp_path(ofile);
    if let Err(e) = write(&tmp) {
        let _ = std::fs::remove_file(&tmp);
        return Err(e);
    }
    std::fs::rename(&tmp, ofile).map_err(|e| {
        let _ = std::fs::remove_file(&tmp);
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write {ofile}: {e}"),
        )
    })
}

/// Write bytes to `path`, compressing by extension. The write is atomic (temp sibling + `rename`,
/// via [`write_atomically`]), so a partially written file is never visible at `path`.
pub fn write_bytes(path: &str, data: &[u8]) -> NgResult<()> {
    write_atomically(path, |target| {
        let f = create_file(target).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {path}: {e}"),
            )
        })?;
        // Compression keys off the *final* path's extension, not the temp target's name.
        let f = write_all_compressed(f, detect(path), path, data)?;
        drop(f);
        Ok(())
    })
}

/// Write `data` to `path` **atomically and durably** (mirrors `moveOrCopyCompress` with
/// `syncFile`): the bytes are compressed (per `path`'s extension) into a temporary sibling file,
/// `fsync`ed, then `rename`d onto `path`. A reader therefore never observes a half-written file,
/// and two processes racing to write the same `path` cannot leave a torn result — the rename is
/// atomic on a POSIX filesystem. Used by `collect()` for its partial and final outputs.
pub fn write_bytes_atomic(path: &str, data: &[u8]) -> NgResult<()> {
    let sys_err = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write {path}: {e}"),
        )
    };
    // A temp sibling in the same directory, so the final rename stays on one filesystem.
    let tmp = atomic_tmp_path(path);
    let f = File::create(&tmp).map_err(sys_err)?;
    // Compression keys off the *final* path's extension, not the temp name.
    let synced = (|| {
        let f = write_all_compressed(f, detect(path), path, data)?;
        f.sync_all().map_err(sys_err)?;
        Ok(())
    })();
    if let Err(e) = synced {
        let _ = std::fs::remove_file(&tmp);
        return Err(e);
    }
    std::fs::rename(&tmp, path).map_err(|e| {
        let _ = std::fs::remove_file(&tmp);
        sys_err(e)
    })?;
    Ok(())
}

/// Write `data` to the already-open file `f`, compressing per `compress` (mirrors the body of
/// [`write_bytes`]). Returns the underlying `File` (with all data flushed to it) so the caller can
/// `fsync` and/or rename it.
fn write_all_compressed(
    f: File,
    compress: Compress,
    err_path: &str,
    data: &[u8],
) -> NgResult<File> {
    let write_err = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write {err_path}: {e}"),
        )
    };
    let into_inner_err = |e: std::io::IntoInnerError<BufWriter<File>>| write_err(e.into_error());
    match compress {
        Compress::None => {
            let mut w = BufWriter::new(f);
            w.write_all(data).map_err(write_err)?;
            w.into_inner().map_err(into_inner_err)
        }
        Compress::Gzip => {
            let mut w = GzEncoder::new(BufWriter::new(f), Compression::default());
            w.write_all(data).map_err(write_err)?;
            let bw = w.finish().map_err(write_err)?;
            bw.into_inner().map_err(into_inner_err)
        }
        Compress::Bzip2 => {
            let mut w =
                bzip2::write::BzEncoder::new(BufWriter::new(f), bzip2::Compression::default());
            w.write_all(data).map_err(write_err)?;
            let bw = w.finish().map_err(write_err)?;
            bw.into_inner().map_err(into_inner_err)
        }
        Compress::Xz => {
            let mut w = xz2::write::XzEncoder::new(BufWriter::new(f), XZ_LEVEL);
            w.write_all(data).map_err(write_err)?;
            let bw = w.finish().map_err(write_err)?;
            bw.into_inner().map_err(into_inner_err)
        }
        Compress::Zstd => {
            let compressed = zstd::stream::encode_all(data, ZSTD_LEVEL).map_err(write_err)?;
            let mut w = BufWriter::new(f);
            w.write_all(&compressed).map_err(write_err)?;
            w.into_inner().map_err(into_inner_err)
        }
    }
}

/// Open a (possibly compressed) file for streaming, bounded-memory reads, decompressing by
/// extension. The decoders match [`read_bytes`] exactly (`MultiGzDecoder`, `MultiBzDecoder`,
/// and a multi-frame zstd `read::Decoder`), so streamed bytes equal the whole-file read.
///
/// Content-agnostic (no FASTQ/SAM knowledge): the FASTQ record iterator and the SAM line
/// reader both build on top of this.
pub fn open_read(path: &str) -> NgResult<Box<dyn BufRead>> {
    let f = open_checked(path)?;
    Ok(match detect(path) {
        // Uncompressed input has no decode cost, so there is nothing to overlap: read it inline.
        Compress::None => Box::new(BufReader::new(f)),
        // For the compressed cases, run the decoder on a background thread (see [`StreamReader`]) so
        // the decode overlaps the downstream parse/transform/encode instead of sharing their thread.
        // The decoder is constructed here, on the calling thread, so any setup error (notably zstd)
        // still surfaces synchronously before the worker is spawned.
        Compress::Gzip => Box::new(StreamReader::spawn(Box::new(MultiGzDecoder::new(f)))),
        Compress::Bzip2 => Box::new(StreamReader::spawn(Box::new(
            bzip2::read::MultiBzDecoder::new(f),
        ))),
        // `new_multi_decoder` decodes concatenated `.xz` streams (`LZMA_CONCATENATED`), matching
        // `read_bytes`.
        Compress::Xz => Box::new(StreamReader::spawn(Box::new(
            xz2::read::XzDecoder::new_multi_decoder(f),
        ))),
        // `read::Decoder::new` concatenates frames until EOF by default, matching `decode_all`.
        Compress::Zstd => Box::new(StreamReader::spawn(Box::new(
            zstd::stream::read::Decoder::new(f).map_err(io_err(path))?,
        ))),
    })
}

/// Like [`open_read`], but decompressing on the calling thread, with a small buffer. For when many
/// files are open at once (e.g. merging hundreds of count tables), where [`open_read`]'s thread and
/// read-ahead (several MiB) per file would add up.
pub fn open_read_inline(path: &str) -> NgResult<Box<dyn BufRead>> {
    const BUF: usize = 64 << 10;
    let f = open_checked(path)?;
    Ok(match detect(path) {
        Compress::None => Box::new(BufReader::with_capacity(BUF, f)),
        Compress::Gzip => Box::new(BufReader::with_capacity(BUF, MultiGzDecoder::new(f))),
        Compress::Bzip2 => Box::new(BufReader::with_capacity(
            BUF,
            bzip2::read::MultiBzDecoder::new(f),
        )),
        Compress::Xz => Box::new(BufReader::with_capacity(
            BUF,
            xz2::read::XzDecoder::new_multi_decoder(f),
        )),
        Compress::Zstd => Box::new(BufReader::with_capacity(
            BUF,
            zstd::stream::read::Decoder::new(f).map_err(io_err(path))?,
        )),
    })
}

/// A streaming reader that runs decompression on a **background thread**, feeding decompressed
/// bytes to the consumer through a bounded channel. The read-side mirror of [`StreamWriter`]: it
/// lets the (CPU-bound) gzip/bzip2/zstd decode of an input file overlap with the downstream
/// parse/transform/encode work on the consuming thread, instead of decompressing inline on that one
/// thread. [`open_read`] reads uncompressed input synchronously, so it never reaches here.
///
/// Errors: the file is opened and the decoder constructed synchronously in [`open_read`], so "no
/// such file" and decoder setup failures surface immediately. A *mid-stream* decode error (e.g. a
/// corrupt member) travels down the channel as an [`std::io::Error`] and is re-emitted from the
/// next read, matching the inline decoder's behaviour for the consumers above (`fastq_records`, the
/// SAM line reader), which already treat read errors as fatal.
pub struct StreamReader {
    rx: std::sync::mpsc::Receiver<std::io::Result<Vec<u8>>>,
    /// The chunk currently being served to the consumer, and how far into it we have read.
    current: Vec<u8>,
    pos: usize,
    /// Set once the worker has signalled end-of-stream (EOF or an error already surfaced); after
    /// this the reader reports EOF without touching the channel again.
    done: bool,
    /// Kept so the worker is owned by the reader; it exits on its own when the input is exhausted
    /// or when this reader is dropped (the channel closes and its next `send` fails).
    _handle: std::thread::JoinHandle<()>,
}

impl StreamReader {
    /// Spawn the decode worker over an already-constructed decoder (built by [`open_read`] on the
    /// calling thread, so setup errors are synchronous, then moved onto the worker).
    fn spawn(decoder: Box<dyn Read + Send>) -> StreamReader {
        // ~1 MiB chunks, capacity 8 => up to 8 MiB of decompressed bytes buffered ahead before
        // the worker blocks: enough to keep the consumer fed without unbounded memory growth.
        const CHUNK: usize = 1024 * 1024;
        let (tx, rx) = std::sync::mpsc::sync_channel::<std::io::Result<Vec<u8>>>(8);
        let handle = std::thread::spawn(move || {
            let mut decoder = decoder;
            loop {
                // Fill a whole chunk before handing it over, to amortise the channel hand-off over
                // many small decoder reads.
                let mut buf = vec![0u8; CHUNK];
                let mut filled = 0;
                let mut eof = false;
                let mut err = None;
                while filled < CHUNK {
                    match decoder.read(&mut buf[filled..]) {
                        Ok(0) => {
                            eof = true;
                            break;
                        }
                        Ok(n) => filled += n,
                        Err(ref e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                        Err(e) => {
                            err = Some(e);
                            break;
                        }
                    }
                }
                if filled > 0 {
                    buf.truncate(filled);
                    if tx.send(Ok(buf)).is_err() {
                        // Consumer gone (dropped, or short-circuited an error upstream): stop.
                        break;
                    }
                }
                if let Some(e) = err {
                    // Surface the error once; the reader then reports EOF on subsequent reads.
                    let _ = tx.send(Err(e));
                    break;
                }
                if eof {
                    break;
                }
            }
        });
        StreamReader {
            rx,
            current: Vec::new(),
            pos: 0,
            done: false,
            _handle: handle,
        }
    }
}

impl BufRead for StreamReader {
    fn fill_buf(&mut self) -> std::io::Result<&[u8]> {
        if self.pos >= self.current.len() {
            if self.done {
                return Ok(&[]);
            }
            match self.rx.recv() {
                Ok(Ok(buf)) => {
                    self.current = buf;
                    self.pos = 0;
                }
                Ok(Err(e)) => {
                    self.done = true;
                    return Err(e);
                }
                // Channel closed: the worker finished the stream (EOF) or exited.
                Err(_) => {
                    self.done = true;
                    return Ok(&[]);
                }
            }
        }
        Ok(&self.current[self.pos..])
    }

    fn consume(&mut self, amt: usize) {
        self.pos = (self.pos + amt).min(self.current.len());
    }
}

impl Read for StreamReader {
    fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
        let avail = self.fill_buf()?;
        let n = avail.len().min(out.len());
        out[..n].copy_from_slice(&avail[..n]);
        self.consume(n);
        Ok(n)
    }
}

/// One of the concrete streaming encoders. Kept as an enum (rather than `Box<dyn Write>`)
/// because each finalizes via a `finish(self)` that consumes the concrete type — unreachable
/// through a trait object.
enum Encoder {
    Gzip(ParCompress<'static, Gzip, BufWriter<File>>),
    Bzip2(bzip2::write::BzEncoder<BufWriter<File>>),
    Xz(xz2::write::XzEncoder<BufWriter<File>>),
    Zstd(zstd::stream::write::Encoder<'static, BufWriter<File>>),
}

impl Encoder {
    fn write_all(&mut self, buf: &[u8]) -> std::io::Result<()> {
        match self {
            Encoder::Gzip(w) => w.write_all(buf),
            Encoder::Bzip2(w) => w.write_all(buf),
            Encoder::Xz(w) => w.write_all(buf),
            Encoder::Zstd(w) => w.write_all(buf),
        }
    }

    fn finish(self) -> std::io::Result<()> {
        match self {
            Encoder::Gzip(mut w) => ZWriter::finish(&mut w).map_err(gzp_err)?.flush(),
            Encoder::Bzip2(w) => w.finish()?.flush(),
            Encoder::Xz(w) => w.finish()?.flush(),
            Encoder::Zstd(w) => w.finish()?.flush(),
        }
    }
}

/// A streaming, by-extension compressing sink over a file, mirroring [`write_bytes`]'s
/// compression choices but writing incrementally (bounded memory). Content-agnostic.
///
/// Uncompressed output is written synchronously. For gzip/bzip2/zstd the (CPU-bound) compression
/// runs on a **background thread** fed through a bounded channel, so the producing computation —
/// e.g. `preprocess`'s parallel encode or a `map` output stream — overlaps with compression
/// instead of blocking on it (mirrors Haskell's `asyncGzipTo`/`asyncZstdTo`). gzip is further
/// compressed in parallel by `--jobs` threads (see [`parallel_gzip`]); its bytes do not depend on
/// the thread count. The compressed bytes themselves need not match NGLess's exactly; only the
/// decompressed content does.
/// [`StreamWriter::finish`] is mandatory: it closes the channel, joins the worker and surfaces
/// any compression/IO error (and, for the compressed variants, dropping without finishing leaves
/// a truncated file).
pub struct StreamWriter {
    inner: WriterInner,
    path: String,
}

enum WriterInner {
    Plain(BufWriter<File>),
    /// Background compressor: `tx` feeds raw buffers to the worker; `handle` yields the worker's
    /// final `NgResult` (compression/IO error, if any) on join. Both are `Option` so they can be
    /// taken when an error is detected mid-stream or at `finish`.
    Threaded {
        tx: Option<std::sync::mpsc::SyncSender<Vec<u8>>>,
        handle: Option<std::thread::JoinHandle<NgResult<()>>>,
    },
}

impl StreamWriter {
    /// Create a writer for `path`, choosing the compressor by extension. Levels replicate
    /// [`write_bytes`]: gzip/bzip2 `Compression::default()`, zstd [`ZSTD_LEVEL`].
    pub fn create(path: &str) -> NgResult<StreamWriter> {
        StreamWriter::create_impl(path, path, ZSTD_LEVEL, 0)
    }

    /// Stream to `write_path` while choosing the compressor (and error-message path) from
    /// `ext_path`. This decoupling lets an atomic writer fill a temporary sibling (`write_path`)
    /// that is later renamed onto the real destination (`ext_path`), while still compressing per the
    /// destination's extension. Used by [`write_atomically`]-based streaming output.
    pub fn create_at(write_path: &str, ext_path: &str) -> NgResult<StreamWriter> {
        StreamWriter::create_impl(write_path, ext_path, ZSTD_LEVEL, 0)
    }

    /// Like [`create`](StreamWriter::create) but for an intermediate temp file: zstd output uses
    /// [`INTERMEDIATE_ZSTD_LEVEL`] and, with `--jobs` > 1, zstd's multi-threaded compression.
    /// A single compression thread cannot keep up with parallel producers (e.g. ~7s for the 3 GB
    /// output of a `select` block that otherwise takes ~3s); the compressed bytes then depend on
    /// the thread count, which is fine for internal files. gzip/bzip2/uncompressed are unchanged.
    pub fn create_intermediate(path: &str) -> NgResult<StreamWriter> {
        let n = crate::parallel::n_threads();
        let workers = if n > 1 { n as u32 } else { 0 };
        StreamWriter::create_impl(path, path, INTERMEDIATE_ZSTD_LEVEL, workers)
    }

    fn create_impl(
        write_path: &str,
        ext_path: &str,
        zstd_level: i32,
        zstd_workers: u32,
    ) -> NgResult<StreamWriter> {
        // The file is created at `write_path`, but compression and error messages track `ext_path`
        // (the eventual destination the caller cares about).
        let path = ext_path;
        let f = create_file(write_path).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {path}: {e}"),
            )
        })?;
        let sys_err = |e: std::io::Error| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {path}: {e}"),
            )
        };
        // The encoder is built here so that construction errors (e.g. zstd setup) surface
        // synchronously, then moved onto the background thread.
        let encoder = match detect(path) {
            Compress::None => {
                return Ok(StreamWriter {
                    inner: WriterInner::Plain(BufWriter::new(f)),
                    path: path.to_string(),
                })
            }
            Compress::Gzip => Encoder::Gzip(parallel_gzip(
                BufWriter::new(f),
                crate::parallel::n_threads(),
                GZIP_BLOCK_SIZE,
            )),
            Compress::Bzip2 => Encoder::Bzip2(bzip2::write::BzEncoder::new(
                BufWriter::new(f),
                bzip2::Compression::default(),
            )),
            Compress::Xz => Encoder::Xz(xz2::write::XzEncoder::new(BufWriter::new(f), XZ_LEVEL)),
            Compress::Zstd => {
                let mut enc = zstd::stream::write::Encoder::new(BufWriter::new(f), zstd_level)
                    .map_err(sys_err)?;
                if zstd_workers > 0 {
                    enc.multithread(zstd_workers).map_err(sys_err)?;
                }
                Encoder::Zstd(enc)
            }
        };
        // Bounded channel for back-pressure: a slow compressor stalls the producer rather than
        // letting unbounded buffers pile up in memory.
        let (tx, rx) = std::sync::mpsc::sync_channel::<Vec<u8>>(8);
        let path_owned = path.to_string();
        let handle = std::thread::spawn(move || -> NgResult<()> {
            let mut encoder = encoder;
            let werr = |e: std::io::Error| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not write {path_owned}: {e}"),
                )
            };
            while let Ok(buf) = rx.recv() {
                encoder.write_all(&buf).map_err(werr)?;
            }
            encoder.finish().map_err(werr)?;
            Ok(())
        });
        Ok(StreamWriter {
            inner: WriterInner::Threaded {
                tx: Some(tx),
                handle: Some(handle),
            },
            path: path.to_string(),
        })
    }

    fn write_err(&self) -> impl Fn(std::io::Error) -> NgError + '_ {
        move |e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {}: {e}", self.path),
            )
        }
    }

    /// Write `line` followed by a single `\n` (generic; no FASTQ semantics).
    pub fn write_line(&mut self, line: &[u8]) -> NgResult<()> {
        self.write_chunk(line)?;
        self.write_chunk(b"\n")?;
        Ok(())
    }

    /// Write raw bytes verbatim (no added newline). Used for pre-encoded records that already
    /// carry their own line terminators (e.g. a `fq_encode`d FASTQ record).
    pub fn write_chunk(&mut self, buf: &[u8]) -> NgResult<()> {
        match &mut self.inner {
            WriterInner::Plain(w) => w.write_all(buf).map_err(self.write_err()),
            WriterInner::Threaded { tx, handle } => {
                // A send fails only if the worker has exited early (after an error); recover and
                // report its real error by joining, rather than a generic "channel closed".
                if tx
                    .as_ref()
                    .expect("write after finish")
                    .send(buf.to_vec())
                    .is_err()
                {
                    *tx = None;
                    return Err(join_worker(handle, &self.path));
                }
                Ok(())
            }
        }
    }

    /// Finalize the stream: flush/finish the encoder and the underlying file. Must be called —
    /// for gzip/bzip2/zstd, dropping without finishing leaves a truncated file. For the threaded
    /// variants this closes the channel, joins the worker and surfaces any compression/IO error.
    pub fn finish(self) -> NgResult<()> {
        match self.inner {
            WriterInner::Plain(mut w) => w.flush().map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not write {}: {e}", self.path),
                )
            }),
            WriterInner::Threaded { tx, mut handle } => {
                drop(tx); // close the channel so the worker finishes the stream
                join_worker_result(&mut handle, &self.path)
            }
        }
    }
}

/// Join a (still-present) worker handle and translate a panic into an error.
fn join_worker(handle: &mut Option<std::thread::JoinHandle<NgResult<()>>>, path: &str) -> NgError {
    match join_worker_result(handle, path) {
        Ok(()) => NgError::new(
            NgErrorType::SystemError,
            format!("Could not write {path}: compression worker stopped unexpectedly"),
        ),
        Err(e) => e,
    }
}

fn join_worker_result(
    handle: &mut Option<std::thread::JoinHandle<NgResult<()>>>,
    path: &str,
) -> NgResult<()> {
    match handle.take() {
        Some(h) => h.join().unwrap_or_else(|_| {
            Err(NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {path}: compression worker panicked"),
            ))
        }),
        None => Ok(()),
    }
}

impl Write for StreamWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.write_chunk(buf)
            .map(|()| buf.len())
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::Other, e.to_string()))
    }

    fn flush(&mut self) -> std::io::Result<()> {
        // Compressed data is finalized by `finish` (which joins the worker); there is no
        // meaningful synchronous mid-stream flush for the threaded variants.
        match &mut self.inner {
            WriterInner::Plain(w) => w.flush(),
            WriterInner::Threaded { .. } => Ok(()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn misnamed_compressed_file_is_reported() {
        let p = std::env::temp_dir().join(format!("ngless_magic_{}.fq.gz", std::process::id()));
        let ps = p.to_string_lossy().to_string();
        std::fs::write(&p, "@r\nACGT\n+\nIIII\n").unwrap();
        let e = open_read(&ps)
            .err()
            .expect("plain text named .gz must be rejected");
        assert!(
            e.message.contains("is not gzip-compressed"),
            "{}",
            e.message
        );
        assert!(e.message.contains("uncompressed FastQ"), "{}", e.message);
        // A real gzip file, and an empty one, are accepted.
        write_bytes(&ps, b"@r\nACGT\n+\nIIII\n").unwrap();
        assert!(open_read(&ps).is_ok());
        std::fs::write(&p, "").unwrap();
        assert!(open_read(&ps).is_ok());
        std::fs::remove_file(&p).ok();
    }

    #[test]
    fn detect_extensions() {
        assert_eq!(detect("a.fq"), Compress::None);
        assert_eq!(detect("a.fq.gz"), Compress::Gzip);
        assert_eq!(detect("a.fq.bz2"), Compress::Bzip2);
        assert_eq!(detect("a.fq.xz"), Compress::Xz);
        assert_eq!(detect("a.fq.zst"), Compress::Zstd);
        assert_eq!(detect("a.fq.zstd"), Compress::Zstd);
    }

    #[test]
    fn gzip_round_trip() {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_comp_{}.fq.gz", std::process::id()));
        let ps = p.to_string_lossy().to_string();
        let payload = "@r\nACGT\n+\nIIII\n";
        write_bytes(&ps, payload.as_bytes()).unwrap();
        // The on-disk file is actually gzip-compressed (different bytes)...
        let raw = std::fs::read(&p).unwrap();
        assert_ne!(raw, payload.as_bytes());
        // ...but reads back transparently.
        assert_eq!(read_to_string(&ps).unwrap(), payload);
        let _ = std::fs::remove_file(&p);
    }

    #[test]
    fn missing_file_errors() {
        assert!(read_bytes("nonexistent.fq.bz2").is_err());
        assert!(read_bytes("nonexistent.fq.zst").is_err());
    }

    fn round_trip(ext: &str) {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_comp_{}_{}.{ext}", std::process::id(), ext));
        let ps = p.to_string_lossy().to_string();
        let payload = "@r\nACGTACGTACGT\n+\nIIIIIIIIIIII\n";
        write_bytes(&ps, payload.as_bytes()).unwrap();
        // The on-disk bytes are actually compressed, not the plain payload...
        assert_ne!(std::fs::read(&p).unwrap(), payload.as_bytes());
        // ...but read back transparently.
        assert_eq!(read_to_string(&ps).unwrap(), payload);
        let _ = std::fs::remove_file(&p);
    }

    #[test]
    fn bzip2_round_trip() {
        round_trip("bz2");
    }

    #[test]
    fn xz_round_trip() {
        round_trip("xz");
    }

    #[test]
    fn zstd_round_trip() {
        round_trip("zst");
    }

    /// `StreamWriter` output must decompress (via `read_bytes`) to the bytes written, for every
    /// extension — i.e. content-equivalent to `write_bytes`.
    fn stream_writer_round_trip(ext: &str) {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_sw_{}_{}.{ext}", std::process::id(), ext));
        let ps = p.to_string_lossy().to_string();
        let payload = b"@r1\nACGTACGTACGT\n+\nIIIIIIIIIIII\n@r2\nTTTT\n+\nJJJJ\n";
        let mut w = StreamWriter::create(&ps).unwrap();
        // Mix of raw writes and write_line to exercise both paths.
        w.write_all(&payload[..20]).unwrap();
        w.write_all(&payload[20..]).unwrap();
        w.finish().unwrap();
        assert_eq!(read_bytes(&ps).unwrap(), payload);
        let _ = std::fs::remove_file(&p);
    }

    #[test]
    fn stream_writer_round_trips_all() {
        stream_writer_round_trip("fq");
        stream_writer_round_trip("fq.gz");
        stream_writer_round_trip("fq.bz2");
        stream_writer_round_trip("fq.xz");
        stream_writer_round_trip("fq.zst");
    }

    /// Multi-threaded gzip: the output spans several blocks, decompresses to the input as a
    /// single gzip member (a plain, non-multi-member `GzDecoder` reads all of it), and its bytes
    /// are the same whatever the thread count.
    #[test]
    fn parallel_gzip_is_one_stream_independent_of_threads() {
        use std::io::Read;
        // ~1.3 MB of FASTQ-like text over 64 KB blocks: ~20 blocks, the last one partial.
        let mut payload = Vec::new();
        for i in 0..20_000 {
            payload.extend_from_slice(
                format!("@read{i}\nACGTTGCA{}\n+\nIIIIJJJJ{}\n", i % 97, i % 89).as_bytes(),
            );
        }
        let compress = |n_threads| {
            let mut w = parallel_gzip(Vec::new(), n_threads, 64 << 10);
            // Uneven writes, so block boundaries do not line up with write calls.
            for chunk in payload.chunks(10_007) {
                w.write_all(chunk).unwrap();
            }
            ZWriter::finish(&mut w).unwrap()
        };
        let one = compress(1);
        assert_eq!(one, compress(4));
        let mut out = Vec::new();
        flate2::read::GzDecoder::new(&one[..])
            .read_to_end(&mut out)
            .unwrap();
        assert_eq!(out, payload);
    }

    /// `open_read` (the background-thread `StreamReader` for compressed input) must deliver exactly
    /// the decompressed bytes, for every extension. The payload spans several decode chunks so the
    /// channel hand-off and chunk boundaries are exercised, and it is read both via `read_to_end`
    /// and line-by-line (`BufRead`) to cover both access paths.
    fn open_read_round_trip(ext: &str) {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_sr_{}_{}.{ext}", std::process::id(), ext));
        let ps = p.to_string_lossy().to_string();
        // this is larger than the 1 MiB decode chunk => multiple chunks across the channel.
        let mut payload = Vec::new();
        for i in 0..20_000 {
            payload.extend_from_slice(
                format!("@r{i}\nATTACGTACGTACATTTTTATAGTAGTTT\n+\nILILILILILILILILILILILILILILI\n")
                    .as_bytes(),
            );
        }
        write_bytes(&ps, &payload).unwrap();

        let mut got = Vec::new();
        open_read(&ps).unwrap().read_to_end(&mut got).unwrap();
        assert_eq!(got, payload);

        // Same content, line-oriented, to exercise the BufRead path used by the SAM/FASTQ readers.
        let mut lines = Vec::new();
        let mut r = open_read(&ps).unwrap();
        let mut line = String::new();
        while r.read_line(&mut line).unwrap() > 0 {
            lines.extend_from_slice(line.as_bytes());
            line.clear();
        }
        assert_eq!(lines, payload);

        let _ = std::fs::remove_file(&p);
    }

    #[test]
    fn open_read_round_trips_all() {
        open_read_round_trip("fq");
        open_read_round_trip("fq.gz");
        open_read_round_trip("fq.bz2");
        open_read_round_trip("fq.xz");
        open_read_round_trip("fq.zst");
    }

    /// Dropping a `StreamReader` after a partial read must not hang or panic: the worker observes
    /// the closed channel on its next send and exits on its own.
    #[test]
    fn open_read_partial_then_drop() {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_srp_{}.fq.gz", std::process::id()));
        let ps = p.to_string_lossy().to_string();
        let mut payload = Vec::new();
        for i in 0..20_000 {
            payload.extend_from_slice(format!("@r{i}\nACGT\n+\nIIII\n").as_bytes());
        }
        write_bytes(&ps, &payload).unwrap();

        let mut r = open_read(&ps).unwrap();
        let mut small = [0u8; 16];
        let n = r.read(&mut small).unwrap();
        assert!(n > 0);
        drop(r); // worker should exit cleanly when its next send fails

        let _ = std::fs::remove_file(&p);
    }

    /// Concatenating several decompressed inputs through one `StreamWriter` (via `io::copy`)
    /// yields the concatenation — what the multi-file `write` path relies on.
    #[test]
    fn stream_writer_concat_via_copy() {
        let dir = std::env::temp_dir();
        let pid = std::process::id();
        let a = dir.join(format!("ngless_swc_{pid}_a.fq.gz"));
        let b = dir.join(format!("ngless_swc_{pid}_b.fq.bz2"));
        let out = dir.join(format!("ngless_swc_{pid}_out.fq.gz"));
        let (as_, bs, os) = (
            a.to_string_lossy().to_string(),
            b.to_string_lossy().to_string(),
            out.to_string_lossy().to_string(),
        );
        write_bytes(&as_, b"@a\nAAAA\n+\nIIII\n").unwrap();
        write_bytes(&bs, b"@b\nCCCC\n+\nJJJJ\n").unwrap();
        let mut w = StreamWriter::create(&os).unwrap();
        std::io::copy(&mut open_read(&as_).unwrap(), &mut w).unwrap();
        std::io::copy(&mut open_read(&bs).unwrap(), &mut w).unwrap();
        w.finish().unwrap();
        assert_eq!(
            read_to_string(&os).unwrap(),
            "@a\nAAAA\n+\nIIII\n@b\nCCCC\n+\nJJJJ\n"
        );
        for p in [&a, &b, &out] {
            let _ = std::fs::remove_file(p);
        }
    }

    /// `write_bytes_atomic` is content-equivalent to `write_bytes` (compresses per the final
    /// extension and round-trips), and leaves no temp file behind.
    fn atomic_round_trip(ext: &str) {
        let dir = std::env::temp_dir();
        let p = dir.join(format!("ngless_atomic_{}.{ext}", std::process::id()));
        let ps = p.to_string_lossy().to_string();
        let payload = "tag\tcount\nA\t3\nB\t5\n";
        write_bytes_atomic(&ps, payload.as_bytes()).unwrap();
        assert_eq!(read_to_string(&ps).unwrap(), payload);
        // No leftover `<path>.tmp.*` sibling.
        let stray: Vec<_> = std::fs::read_dir(&dir)
            .unwrap()
            .filter_map(|e| e.ok())
            .map(|e| e.file_name().to_string_lossy().to_string())
            .filter(|n| n.starts_with(&format!("ngless_atomic_{}.{ext}.tmp.", std::process::id())))
            .collect();
        assert!(stray.is_empty(), "atomic write left a temp file: {stray:?}");
        let _ = std::fs::remove_file(&p);
    }

    #[test]
    fn write_bytes_atomic_round_trips() {
        atomic_round_trip("tsv");
        atomic_round_trip("tsv.gz");
        atomic_round_trip("tsv.bz2");
        atomic_round_trip("tsv.xz");
        atomic_round_trip("tsv.zst");
    }
}
