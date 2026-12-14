//! The NGLess interpreter (the Rust counterpart of the former `NGLess/Interpret.hs`).
//!
//! It evaluates the whole language (expressions, conditionals, assignment, `using` blocks) and
//! dispatches every builtin function and method, including those of the standard modules
//! (`parallel`, `samtools`, `mocat`, `batch`, ...) and of external (`.ngm`) modules. Heavy
//! lifting is delegated to the domain subsystems: FASTQ handling ([`crate::fastq`]), mapping
//! ([`crate::mapper`], [`crate::minimap2`]), SAM filtering ([`crate::select`]), counting
//! ([`crate::count`]), merging count tables ([`crate::paste`]) and compressed I/O
//! ([`crate::compression`]).
//!
//! Read sets are file-backed (see [`crate::fastq::ReadSet`]): `fastq`/`paired` keep the
//! original files, `preprocess` streams them to fresh temp files, and `write` copies the
//! current files (deriving `pair.1`/`pair.2`/`singles` names for paired sets). This is what
//! makes `write` of an un-preprocessed single-end set byte-identical to its input.

use std::collections::HashMap;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;
use std::time::Duration;

use crate::ast::*;
use crate::errors::{NgError, NgErrorType, NgResult};
use crate::fastq::{self, FastQEncoding, FastQFilePath, ReadSet, ShortRead};
use crate::lockfile::{with_lock_file, LockParameters, WhenExistsStrategy};
use crate::sam::{self, encode_sam_line, group_sam_stream, SamItem, SamLine, SamRecord};
use crate::select::{self, FilterAction, FilterOptions};
use crate::values::{eval_binary, eval_index, eval_unary, show_double, IndexValue, NGLessObject};

use serde::Deserialize;
use std::collections::BTreeMap;

/// A YAML sample manifest for `load_sample_list` (mirrors `SampleFile` in
/// BuiltinModules/Samples.hs). Each sample maps to a list of single-key entries (`{paired: [..]}`
/// or `{single: ..}`). `BTreeMap` keeps samples in the sorted order the Haskell aeson
/// `KeyMap.toList` produces.
#[derive(Deserialize)]
struct SampleFile {
    basedir: Option<String>,
    samples: BTreeMap<String, Vec<BTreeMap<String, serde_yaml::Value>>>,
}

/// Recognised FASTQ file extensions for directory loading (mirrors `exts`).
fn fastq_directory_exts() -> Vec<String> {
    let mut out = Vec::new();
    for fq in [".fq", ".fastq"] {
        for comp in ["", ".gz", ".bz2", ".xz"] {
            out.push(format!("{fq}{comp}"));
        }
    }
    out
}

/// Pair up FASTQ files in a directory by mate suffix (mirrors `matchUp`). Returns the leftover
/// singletons and the paired files (mate1, mate2, optional singles), preserving input order.
#[allow(clippy::type_complexity)]
fn match_up(fqfiles: &[String]) -> NgResult<(Vec<String>, Vec<(String, String, Option<String>)>)> {
    // Pair suffixes: the cross product of the extensions with the three mate-marker pairs.
    let mut paired_ends: Vec<(String, String)> = Vec::new();
    for ext in fastq_directory_exts() {
        for (s1, s2) in [(".1", ".2"), ("_1", "_2"), ("_F", "_R")] {
            paired_ends.push((format!("{s1}{ext}"), format!("{s2}{ext}")));
        }
    }
    // For a file ending in a mate-1 (or mate-2) suffix, recover the (mate1, mate2) base pair.
    let match1 = |fp: &str| -> Option<(String, String)> {
        for (p1, p2) in &paired_ends {
            if let Some(base) = fp.strip_suffix(p1.as_str()) {
                return Some((fp.to_string(), format!("{base}{p2}")));
            }
            if let Some(base) = fp.strip_suffix(p2.as_str()) {
                return Some((format!("{base}{p1}"), fp.to_string()));
            }
        }
        None
    };
    // `nub` over the matched pairs (both pair.1 and pair.2 map to the same record).
    let mut matched1: Vec<(String, String)> = Vec::new();
    for fp in fqfiles {
        if let Some(m) = match1(fp) {
            if !matched1.contains(&m) {
                matched1.push(m);
            }
        }
    }
    let exists = |f: &str| fqfiles.iter().any(|x| x == f);
    let mut paired = Vec::new();
    for (m1, m2) in matched1 {
        if !exists(&m1) {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!("Cannot find match for file: {m2}"),
            ));
        }
        if !exists(&m2) {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!("Cannot find match for file: {m1}"),
            ));
        }
        let singles = build_single(&m1);
        let singles = if exists(&singles) {
            Some(singles)
        } else {
            None
        };
        paired.push((m1, m2, singles));
    }
    // Files not used by any pair (incl. the matched singles) are singletons.
    let mut used: Vec<&str> = Vec::new();
    for (a, b, c) in &paired {
        used.push(a);
        used.push(b);
        if let Some(c) = c {
            used.push(c);
        }
    }
    let singletons = fqfiles
        .iter()
        .filter(|f| !used.contains(&f.as_str()))
        .cloned()
        .collect();
    Ok((singletons, paired))
}

/// Derive the singles-file name for a paired sample by replacing `pair.1`/`pair.2` with `single`
/// (mirrors `buildSingle`). Returns a marker that never matches when no `pair.N` is present.
fn build_single(m1: &str) -> String {
    if m1.contains("pair.1") {
        m1.replace("pair.1", "single")
    } else if m1.contains("pair.2") {
        m1.replace("pair.2", "single")
    } else {
        "MARKER_FOR_FILE_WHICH_DOES_NOT_EXIST".to_string()
    }
}

/// Deterministically keep a 1/10 sample of FASTQ records (mirrors `drop90`/`performSubsample`):
/// keep the first 4 of every 40 input lines (one record in ten), then take at most 100000 of the
/// kept lines. Streams: stops reading as soon as the cap is reached. Lines are split on `\n` only
/// (so any `\r` is kept) and every kept line is written with a trailing `\n`.
fn subsample_stream<R: std::io::BufRead, W: std::io::Write>(
    mut input: R,
    mut out: W,
) -> std::io::Result<()> {
    const MAX_KEPT_LINES: usize = 100000;
    let mut line = Vec::new();
    let mut kept = 0usize;
    let mut i = 0usize;
    while kept < MAX_KEPT_LINES {
        line.clear();
        if input.read_until(b'\n', &mut line)? == 0 {
            break;
        }
        if i % 40 < 4 {
            if line.last() != Some(&b'\n') {
                line.push(b'\n');
            }
            out.write_all(&line)?;
            kept += 1;
        }
        i += 1;
    }
    out.flush()
}

/// Tally one read-name group into the `aligned`/`unique` counters (the per-group body of
/// `samStatsC'`).
fn tally_group(group: &[&SamLine], aligned: &mut i64, unique: &mut i64) {
    let is_aligned = group.iter().any(|l| l.is_aligned());
    let same_rname = group.iter().all(|l| l.rname == group[0].rname);
    if is_aligned {
        *aligned += 1;
        if same_rname {
            *unique += 1;
        }
    }
}

/// Streaming `samStatsC'`: compute (total, aligned, unique) read groups directly from a SAM/BAM
/// file without holding it in memory (groups by consecutive read name, mirroring `sam_group_stats`).
fn sam_group_stats_stream(path: &str) -> NgResult<(i64, i64, i64)> {
    let (mut total, mut aligned, mut unique) = (0i64, 0i64, 0i64);
    for item in group_sam_stream(path, true)? {
        if let SamItem::Data(g) = item? {
            total += 1;
            let lines: Vec<&SamLine> = g.iter().map(|(s, _)| s).collect();
            tally_group(&lines, &mut aligned, &mut unique);
        }
    }
    Ok((total, aligned, unique))
}

/// Runtime values of the constants contributed by a standard module (mirrors `modConstants`).
/// The `example` and `batch` modules expose some; the corresponding types live in
/// `modules::module_constants`.
pub fn module_constant_values(name: &str, _version: &str) -> Vec<(String, NGLessObject)> {
    match name {
        "example" => vec![
            ("EXAMPLE_0".to_string(), NGLessObject::Integer(0)),
            ("EXAMPLE_TRUE".to_string(), NGLessObject::Bool(true)),
            (
                "EXAMPLE_HELLO".to_string(),
                NGLessObject::String("Hello".to_string()),
            ),
        ],
        // `JOBINDEX_OR_0` is the batch array-job index or `0` when absent; `JOBINDEX_VALID`
        // reports whether the index was actually found (mirrors `loadModule` in
        // StandardModules/Batch.hs).
        "batch" => {
            let job_id = crate::batch::get_job_index();
            vec![
                (
                    "JOBINDEX_OR_0".to_string(),
                    NGLessObject::Integer(job_id.unwrap_or(0)),
                ),
                (
                    "JOBINDEX_VALID".to_string(),
                    NGLessObject::Bool(job_id.is_some()),
                ),
            ]
        }
        _ => Vec::new(),
    }
}

/// Convert an external-module argument default into a runtime value (mirrors `cargDef`).
fn default_to_object(d: &crate::external_modules::DefaultVal) -> NGLessObject {
    use crate::external_modules::DefaultVal;
    match d {
        DefaultVal::Bool(b) => NGLessObject::Bool(*b),
        DefaultVal::Sym(s) => NGLessObject::Symbol(s.clone()),
        DefaultVal::Int(i) => NGLessObject::Integer(*i),
        DefaultVal::Str(s) => NGLessObject::String(s.clone()),
    }
}

/// The NGLess data directories, in search order (user then global), mirroring `findDataFiles`'s
/// `User <|> Root`. Defined in `crate::reference`; re-exported here for callers that look it up
/// (e.g. external-module resolution in `cli.rs`).
pub use crate::reference::data_directories;

/// `example(input)`: the demo standard module function (mirrors `StandardModules.Example`).
/// Prints diagnostic information (including the Haskell-`show` of its arguments) and returns the
/// input unchanged.
fn execute_example(
    input: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    println!("Called example function 'example'");
    println!("First argument is {}", haskell_show(input));
    let kwargs: Vec<String> = args
        .iter()
        .map(|(k, v)| format!("({:?},{})", k, haskell_show(v)))
        .collect();
    println!("Keyword arguments are [{}]", kwargs.join(","));
    println!("This function does nothing except print this information");
    Ok(input.clone())
}

/// Render an `NGLessObject` in Haskell's derived-`Show` format (as produced by `show` on the
/// Haskell `NGLessObject`). Only the cases reachable from the `example` module are implemented.
fn haskell_show(v: &NGLessObject) -> String {
    match v {
        NGLessObject::String(s) => format!("{s:?}"),
        NGLessObject::Integer(i) => format!("NGOInteger {i}"),
        NGLessObject::Bool(b) => format!("NGOBool {}", if *b { "True" } else { "False" }),
        NGLessObject::Symbol(s) => format!("NGOSymbol {s:?}"),
        NGLessObject::ReadSet { name, readset } => {
            let fqpath = |f: &FastQFilePath| {
                let enc = match f.encoding {
                    FastQEncoding::Sanger => "SangerEncoding",
                    FastQEncoding::Solexa => "SolexaEncoding",
                };
                format!(
                    "FastQFilePath {{fqpathEncoding = {enc}, fqpathFilePath = {:?}}}",
                    f.path.to_string_lossy()
                )
            };
            let pairs: Vec<String> = readset
                .pairs
                .iter()
                .map(|(a, b)| format!("({},{})", fqpath(a), fqpath(b)))
                .collect();
            let singles: Vec<String> = readset.singletons.iter().map(fqpath).collect();
            format!(
                "NGOReadSet {name:?} (ReadSet {{pairedSamples = [{}], singleSamples = [{}]}})",
                pairs.join(","),
                singles.join(",")
            )
        }
        other => format!("{other:?}"),
    }
}

/// `discard_singles(rs)`: drop the singleton reads, keeping the pairs (mirrors
/// `executeDiscardSingles`).
fn execute_discard_singles(expr: &NGLessObject) -> NgResult<NGLessObject> {
    match expr {
        NGLessObject::ReadSet { name, readset } => Ok(NGLessObject::ReadSet {
            name: name.clone(),
            readset: ReadSet {
                pairs: readset.pairs.clone(),
                singletons: Vec::new(),
            },
        }),
        other => Err(NgError::should_not_occur(format!(
            "discard_singles expected a read set, got {other:?}"
        ))),
    }
}

/// `__check_ofile(path, original_lno=N)`: verify the output directory exists and is writable
/// (mirrors `checkOFile` + the `__check_ofile` arm of `executeChecks`). Inserted by
/// [`crate::transform::add_file_checks`] so that a write to a bad directory fails *before* any
/// preceding statement runs.
fn execute_check_ofile(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    let oname = match expr {
        NGLessObject::String(s) => s.clone(),
        other => {
            return Err(NgError::should_not_occur(format!(
                "output file check expected a string, got {other:?}"
            )))
        }
    };
    let lno = match lookup_arg(args, "original_lno") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    if let Some(err) = check_ofile(&oname) {
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!("{err} (used in line {lno})."),
        ));
    }
    Ok(NGLessObject::Void)
}

/// `__check_ifile(path, original_lno=N)`: verify an input file exists and is readable (mirrors the
/// `__check_ifile` arm of `executeChecks`). Inserted by [`crate::transform::add_file_checks`] for
/// *non-constant* input paths, so a missing file is reported right after the variable it depends on
/// is bound rather than when the file is finally read. The literal path is checked (no search-path
/// expansion), matching Haskell.
fn execute_check_ifile(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    // Mirrors `filepathOrTypeError`: the checked argument may be a plain path string, a
    // `Filename`, or a `SequenceSet` (e.g. `map(..., fafile=assemble(...))`), each of which
    // carries a file path to verify.
    let fname = match expr {
        NGLessObject::String(s) | NGLessObject::Filename(s) | NGLessObject::SequenceSet(s) => {
            s.clone()
        }
        other => {
            return Err(NgError::script(format!(
                "Expected a filepath (received {other:?}) in context 'checking input file'"
            )))
        }
    };
    let lno = match lookup_arg(args, "original_lno") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    if let Some(err) = crate::suggestion::check_file_readable(&fname) {
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!("{err} (used in line {lno})."),
        ));
    }
    Ok(NGLessObject::Void)
}

/// `__check_index_access(list, original_lno=N, index1=ix)`: verify a constant index is in bounds
/// (mirrors the `__check_index_access` arm of `executeChecks`). Inserted by
/// [`crate::transform::add_index_checks`] and floated up to just after the list's assignment, so an
/// out-of-bounds constant index fails *early* rather than when the index is finally evaluated.
fn execute_check_index_access(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    // Only lists carry a bounds check; non-list targets (e.g. a read indexed by a single int) are
    // a no-op here and surface any error at evaluation time, as before.
    let vs = match expr {
        NGLessObject::List(vs) => vs,
        _ => return Ok(NGLessObject::Void),
    };
    let lno = match lookup_arg(args, "original_lno") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    let index1 = match lookup_arg(args, "index1") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    let name = match lookup_arg(args, "array_name") {
        Some(NGLessObject::String(s)) => Some(s.as_str()),
        _ => None,
    };
    if index1 < 0 || index1 >= vs.len() as i64 {
        return Err(NgError::script(crate::values::index_error_message(
            &format!("Index access on line {lno} is invalid.\n"),
            name,
            index1,
            vs,
        )));
    }
    Ok(NGLessObject::Void)
}

/// `__check_readset(readset, original_lno=N)`: verify every FASTQ file backing a read set is
/// readable (mirrors the `__check_readset` arm of `executeChecks`). Inserted by
/// [`crate::transform::add_rs_checks`] and floated up to just after the read set's assignment, so a
/// missing/unreadable input surfaces right when the read set is bound rather than only when
/// `preprocess` finally streams it.
fn execute_check_readset(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    let (name, readset) = match expr {
        NGLessObject::ReadSet { name, readset } => (name, readset),
        _ => return Ok(NGLessObject::Void),
    };
    let lno = match lookup_arg(args, "original_lno") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    // `catPairs pairs ++ singles`: each pair's two mates in order, then the singletons.
    let mut files: Vec<&std::path::Path> = Vec::new();
    for (a, b) in &readset.pairs {
        files.push(&a.path);
        files.push(&b.path);
    }
    for s in &readset.singletons {
        files.push(&s.path);
    }
    for f in files {
        let r = f.to_string_lossy();
        crate::output::trace(lno as usize, &format!("Checking file {r}."));
        if let Some(err) = crate::suggestion::check_file_readable(&r) {
            return Err(NgError::new(
                NgErrorType::SystemError,
                format!("Cannot read file '{r}' for sample '{name}'. {err} (used in line {lno})."),
            ));
        }
    }
    Ok(NGLessObject::Void)
}

/// `__check_count(__VOID, original_lno=N, <count kwargs>)`: when a `count()` uses a `functional_map`,
/// verify up front that every requested feature is a column of that map, failing early with
/// `In call to count() [line N], missing features: ...` (mirrors `executeCountCheck`). Inserted by
/// [`crate::transform::add_counts_check`] and floated up to just after the arguments' variables are
/// bound. Only functional-map mode is checked; `seqname`/`gff_file`/`reference` counts are no-ops
/// here (matching Haskell's `parseAnnotationMode` fallthrough with `mappedref = Nothing`).
fn execute_count_check(args: &[(String, NGLessObject)]) -> NgResult<NGLessObject> {
    let lno = match lookup_arg(args, "original_lno") {
        Some(NGLessObject::Integer(i)) => *i,
        _ => 0,
    };
    let features =
        lookup_string_list(args, "features")?.unwrap_or_else(|| vec!["gene".to_string()]);
    // `seqname` mode short-circuits (features == ["seqname"]); otherwise a `functional_map`
    // triggers the check and any other mode (gff_file / reference / none) is a no-op.
    if features == ["seqname"] {
        return Ok(NGLessObject::Void);
    }
    let Some(fmap) = lookup_opt_string(args, "functional_map") else {
        return Ok(NGLessObject::Void);
    };
    let columns = functional_map_header_columns(&fmap)?;
    let missing: Vec<&String> = features.iter().filter(|f| !columns.contains(f)).collect();
    if !missing.is_empty() {
        let mut msg = format!("In call to count() [line {lno}], missing features:");
        for f in missing {
            msg.push(' ');
            msg.push_str(f);
        }
        return Err(NgError::new(NgErrorType::DataError, msg));
    }
    Ok(NGLessObject::Void)
}

/// Read the header columns of a MOCAT-style functional map: the last of the leading comment lines,
/// or the first line when there is none (mirrors `lastCommentOrHeader fname True`), split on tabs.
/// Unlike [`crate::count`]'s loader, the first (gene-name) column is kept, matching Haskell's
/// `B8.split '\t'` over the whole line.
fn functional_map_header_columns(path: &str) -> NgResult<Vec<String>> {
    let text = crate::compression::read_to_string(path)?;
    let is_comment = |line: &str| line.is_empty() || line.starts_with('#');
    let mut header: Option<&str> = None;
    for line in text.lines() {
        match header {
            None => {
                header = Some(line);
                if !is_comment(line) {
                    break;
                }
            }
            Some(_) if is_comment(line) => header = Some(line),
            Some(_) => break,
        }
    }
    Ok(header
        .map(|h| h.split('\t').map(str::to_string).collect())
        .unwrap_or_default())
}

/// Check that `oname`'s directory exists and is writable (mirrors `checkOFile` in
/// `BuiltinModules/Checks.hs`). Returns an error message, or `None` when the file can be written.
pub(crate) fn check_ofile(oname: &str) -> Option<String> {
    let dirname = take_directory(oname);
    if !std::path::Path::new(&dirname).is_dir() {
        return Some(format!(
            "File name '{oname}' used as output, but directory {dirname} does not exist."
        ));
    }
    if !dir_is_writable(&dirname) {
        return Some(format!(
            "write call to file {oname}, but directory {dirname} is not writable."
        ));
    }
    None
}

/// Check an output *directory* that is only known as the constant leading part of an otherwise
/// computed output path (e.g. `OUTPUT_DIRECTORY </> sample.name() + '.sam'`). Used by
/// [`crate::validation::validate_io`] so that a missing output directory is reported before the
/// script runs, even when the file name itself is only known at run time.
pub(crate) fn check_odir(dirname: &str) -> Option<String> {
    if !std::path::Path::new(dirname).is_dir() {
        return Some(format!(
            "Output directory {dirname} does not exist (it is used as the directory for an output file)."
        ));
    }
    if !dir_is_writable(dirname) {
        return Some(format!(
            "Output directory {dirname} is not writable (it is used as the directory for an output file)."
        ));
    }
    None
}

/// `writable <$> getPermissions dirname`. `Permissions::readonly()` is true only when *no* write
/// bit is set, so this errs toward "writable" (never a false alarm for a user-owned directory).
fn dir_is_writable(dirname: &str) -> bool {
    std::fs::metadata(dirname)
        .map(|m| !m.permissions().readonly())
        .unwrap_or(false)
}

/// `System.FilePath.takeDirectory`: the directory portion of a path, or "." when there is none.
fn take_directory(path: &str) -> String {
    match path.rfind('/') {
        None => ".".to_string(),
        Some(0) => "/".to_string(),
        Some(i) => path[..i].to_string(),
    }
}

/// Make a path absolute relative to the current working directory if it is not already (mirrors
/// `System.Directory.makeAbsolute`, which does not require the path to exist). Used by
/// `getIndexOutput` to mirror a reference under the `--index-path` directory.
fn make_absolute(p: &str) -> PathBuf {
    let path = Path::new(p);
    if path.is_absolute() {
        path.to_path_buf()
    } else {
        std::env::current_dir()
            .map(|c| c.join(path))
            .unwrap_or_else(|_| path.to_path_buf())
    }
}

/// Split a path into components the way `System.FilePath.splitPath` does: each component is a run
/// of non-separator characters followed by its trailing run of separators (so concatenating the
/// components reproduces the original path, e.g. `"/a/b/c"` → `["/", "a/", "b/", "c"]`).
fn split_path(p: &str) -> Vec<String> {
    let chars: Vec<char> = p.chars().collect();
    let mut res = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let start = i;
        while i < chars.len() && chars[i] != '/' {
            i += 1;
        }
        while i < chars.len() && chars[i] == '/' {
            i += 1;
        }
        res.push(chars[start..i].iter().collect());
    }
    res
}

/// Whether `base`'s path components are a prefix of `path`'s (mirrors `isSubPath` in
/// `Interpretation/Map.hs`): an empty `base` is always a sub-path; a `base` longer than `path` is
/// never one.
fn is_sub_path(path: &str, base: &str) -> bool {
    let ps = split_path(path);
    let bs = split_path(base);
    bs.len() <= ps.len() && ps.iter().zip(bs.iter()).all(|(p, b)| p == b)
}

/// Interpret a script body (already type-checked and validated). `temp_dir` is where
/// intermediate FASTQ files (e.g. from `preprocess`) are written.
#[allow(clippy::too_many_arguments)]
pub fn interpret(
    body: &[(usize, Expression)],
    temp_dir: &Path,
    keep_temporary_files: bool,
    script_text: &str,
    search_path: &[String],
    argv: &[String],
    subsample: bool,
    external_modules: Vec<crate::external_modules::ExternalModule>,
    constants: Vec<(String, NGLessObject)>,
    active_mappers: Vec<String>,
) -> NgResult<RunReportData> {
    let mut env = HashMap::new();
    for (name, value) in constants {
        env.insert(name, value);
    }
    let mut interp = Interpreter {
        env,
        temp_files: crate::tempfiles::TempFiles::new(temp_dir, keep_temporary_files),
        cur_lno: AtomicUsize::new(0),
        fq_stats: Mutex::new(Vec::new()),
        map_stats: Mutex::new(Vec::new()),
        script_text: script_text.to_string(),
        search_path: search_path.to_vec(),
        argv: argv.to_vec(),
        subsample,
        external_modules,
        active_mappers,
        held_locks: Vec::new(),
        claimed_locks: Vec::new(),
        finish_ok_messages: Mutex::new(Vec::new()),
        report_dir_override: None,
    };
    let result: NgResult<()> = (|| {
        for (lno, e) in body {
            interp.cur_lno.store(*lno, Ordering::Relaxed);
            crate::output::set_current_line(*lno);
            interp.gc_temps();
            crate::output::trace(*lno, &format!("Interpreting [{lno}]: {e:?}"));
            interp
                .interpret_top(e)
                .map_err(|err| with_script_line(err, *lno))?;
        }
        Ok(())
    })();
    // End-of-run markers for `lock1`/`run_for_all` claims (mirrors the `FinishOkHook` /
    // `registerFailHook` pair): `.finished` on success, `.failed` on error. Best-effort — a
    // marker-write failure must never mask the run's actual result. A `NoErrorExit` (e.g. `get_lock`
    // finding every job finished/running) is Haskell's `exitSuccess` path, which runs *neither* hook,
    // so no marker is written for it.
    let no_error_exit = matches!(
        &result,
        Err(e) if e.kind == NgErrorType::NoErrorExit
    );
    for claim in std::mem::take(&mut interp.claimed_locks) {
        if no_error_exit {
            break;
        }
        let (suffix, line) = match &result {
            Ok(()) => (
                "finished",
                format!(
                    "Finished {} at {}\n",
                    claim.sane_entry,
                    crate::output::finished_timestamp()
                ),
            ),
            Err(e) => ("failed", format!("Execution failed. Execution log:\n{e}\n")),
        };
        let path = format!("{}/{}.{suffix}", claim.lockdir, claim.sane_entry);
        let _ = std::fs::write(&path, line);
    }
    result?;
    crate::output::info(0, "Interpretation finished.");
    // Deferred `FinishOkHook` messages (e.g. `collect()` partial-result guidance): emitted only on
    // success, after "Interpretation finished.", mirroring `triggerHook FinishOkHook` in Main.hs.
    for msg in interp.finish_ok_messages.lock().unwrap().drain(..) {
        crate::output::info(0, &msg);
    }
    // Hand the collected FASTQ/mapping statistics back to the CLI so it can write the end-of-run
    // HTML report (mirrors the report being written from Haskell's global `savedOutput` after
    // `FinishOkHook`). Only reached on success, matching Haskell's `Right ()` guard.
    let fq_stats = std::mem::take(&mut *interp.fq_stats.lock().unwrap());
    let map_stats = std::mem::take(&mut *interp.map_stats.lock().unwrap());
    let report_dir_override = interp.report_dir_override.take();
    Ok(RunReportData {
        fq_stats,
        map_stats,
        report_dir_override,
    })
}

/// Collected per-file FASTQ statistics, in registration order (mirrors the `savedOutput`
/// accumulator). `qcstats({fastq})` serialises these to a TSV; the end-of-run HTML report
/// (`crate::report`) also consumes them, including `lno`/`qual_percentiles` (Haskell's `scriptLno`
/// and `perBaseQ`).
pub(crate) struct FqInfo {
    pub(crate) file: String,
    pub(crate) encoding: String,
    pub(crate) gc_content: f64,
    pub(crate) non_atcg: f64,
    pub(crate) n_seq: i64,
    pub(crate) n_basepairs: i64,
    pub(crate) min_len: i64,
    pub(crate) max_len: i64,
    /// Script line number this stats block was registered at (mirrors `FQInfo.scriptLno`); used
    /// by the report to annotate the corresponding script line with a `QC` link.
    pub(crate) lno: usize,
    /// Per-position `(mean, median, lower_quartile, upper_quartile)` quality (mirrors `perBaseQ`);
    /// charted by the report.
    pub(crate) qual_percentiles: Vec<(i64, i64, i64, i64)>,
}

/// Collected per-`map()`-call mapping statistics (mirrors `MappingInfo`). `qcstats({mapping})`
/// serialises these. The `input_file`/`reference` fields hold temp/index paths exactly as the
/// Haskell code records them, so this output is not byte-reproducible (no test diffs it).
pub(crate) struct MapInfo {
    pub(crate) lno: usize,
    pub(crate) input_file: String,
    pub(crate) reference: String,
    pub(crate) total: i64,
    pub(crate) aligned: i64,
    pub(crate) unique: i64,
}

/// FASTQ + mapping statistics collected over a run, returned by [`interpret`] to the CLI so it can
/// write the end-of-run HTML report (mirrors the `fqOutput`/`mapOutput` parts of Haskell's
/// `savedOutput`, which the report reads globally).
pub struct RunReportData {
    pub(crate) fq_stats: Vec<FqInfo>,
    pub(crate) map_stats: Vec<MapInfo>,
    /// Per-sample report directory requested by `lock1`/`run_for_all` (mirrors the
    /// `nConfReportDirectory` override in `executeLock1OrForAll`); `None` uses the default location.
    pub(crate) report_dir_override: Option<String>,
}

/// One block's worth of preprocessed paired output: the encoded bytes destined for each of the
/// three output files, plus the QC accumulators for that block. Produced in parallel by a worker
/// and then written/merged in order by the serial consumer (see `execute_preprocess`).
#[derive(Default)]
struct PairBlockOut {
    w1: Vec<u8>,
    w2: Vec<u8>,
    ws: Vec<u8>,
    a1: fastq::FastQStatsAcc,
    a2: fastq::FastQStatsAcc,
    as_: fastq::FastQStatsAcc,
    /// Input-side QC of mate 1 / mate 2 (only filled when `__input_qc` is set).
    i1: fastq::FastQStatsAcc,
    i2: fastq::FastQStatsAcc,
}

/// One block's worth of preprocessed singleton output (the singles file only).
#[derive(Default)]
struct SingleBlockOut {
    ws: Vec<u8>,
    as_: fastq::FastQStatsAcc,
    /// Input-side QC (only filled when `__input_qc` is set).
    is: fastq::FastQStatsAcc,
}

struct Interpreter {
    env: HashMap<String, NGLessObject>,
    /// Registry for all temporary files/directories created during the run. Allocating
    /// through it guarantees exclusive (O_EXCL) creation, legal names, and removal of
    /// every temp at the end of the run (unless `--keep-temporary-files`) — the latter
    /// happens when the interpreter, and hence this field, is dropped.
    temp_files: crate::tempfiles::TempFiles,
    /// Line number of the top-level statement currently executing (used for `preproc.lnoN`).
    /// `Atomic`/`Mutex` (rather than `Cell`/`RefCell`) so that `&Interpreter` is `Sync` and can
    /// be shared across the worker threads of `preprocess`; they are only ever touched
    /// single-threaded (before/after the parallel region), so there is no real contention.
    cur_lno: AtomicUsize,
    fq_stats: Mutex<Vec<FqInfo>>,
    /// Collected mapping statistics, one entry per `map()` call (mirrors the `mapOutput`
    /// accumulator). `qcstats({mapping})` serialises these.
    map_stats: Mutex<Vec<MapInfo>>,
    /// The original (verbatim) script source, used by `write(..., auto_comments=[{script}])`
    /// (mirrors `ngleScriptText`).
    script_text: String,
    /// Reference search path (`--search-path`), used to resolve `<references>` placeholders in
    /// `map(..., fafile=...)` (mirrors `nConfSearchPath`).
    search_path: Vec<String>,
    /// The command-line arguments exposed as the `ARGV` constant (`[script_path, ...extra]`,
    /// mirroring `nConfArgv`/`builtin.argv`).
    argv: Vec<String>,
    /// `--subsample`: keep a deterministic 1/10 of reads on FASTQ load (mirrors
    /// `nConfSubsample`).
    subsample: bool,
    /// Loaded external YAML modules, used to dispatch their command functions.
    external_modules: Vec<crate::external_modules::ExternalModule>,
    /// Mappers that may be requested by `map(mapper=...)` (mirrors `ngleMappersActive`). Always
    /// includes `bwa`; `minimap2` is added when the `minimap2` module is imported.
    active_mappers: Vec<String>,
    /// Lock-file guards held by `lock1`/`run_for_all` for the duration of the run (mirrors the
    /// `ReleaseKey`s registered in `executeLock1OrForAll`). Held here so the claimed `.lock` file
    /// stays in place while the entry is processed and is released (removed) when the interpreter is
    /// dropped at the end of the run.
    held_locks: Vec<crate::lockfile::LockGuard>,
    /// Entries claimed via `lock1`/`run_for_all`. After the body completes, each gets a
    /// `<sane>.finished` receipt (on success) or a `<sane>.failed` log (on error). Written once at
    /// the end of the run; `get_lock` uses the markers to skip completed and de-prioritize failed
    /// entries on the next run.
    claimed_locks: Vec<ClaimedLock>,
    /// Informational messages deferred to end-of-run and emitted (at `Info` level) only if the run
    /// succeeds — the port of Haskell's `FinishOkHook`. Used by `collect()` to report that not all
    /// partial results were present yet. `Mutex` so `&Interpreter` stays `Sync`.
    finish_ok_messages: Mutex<Vec<String>>,
    /// Per-sample report directory set by `lock1`/`run_for_all` (mirrors the `setReportDir` update
    /// to `nConfReportDirectory` in `executeLock1OrForAll`). When set, the CLI writes the end-of-run
    /// HTML report here (`ngless-stats/<hash>/<sample>`) instead of the default location. The last
    /// claim wins, matching Haskell's repeated `updateNglEnvironment`.
    report_dir_override: Option<String>,
}

/// An entry claimed by `lock1`/`run_for_all`, recorded so the run can write its end-of-run marker
/// (mirrors the `FinishOkHook` + `registerFailHook` pair in `executeLock1OrForAll`).
struct ClaimedLock {
    lockdir: String,
    /// Sanitized entry name — `get_lock` keys `.finished`/`.failed` off the sane name.
    sane_entry: String,
}

/// Which external mapper a `map()` call uses (mirrors the `Mapper` dispatch in `Map.hs`). Only
/// bwa and minimap2 are implemented; `soap` is not.
#[derive(Clone, Copy, PartialEq, Eq)]
enum MapperKind {
    Bwa,
    Minimap2,
}

impl MapperKind {
    /// Whether a complete index already exists for `fafile` (dispatches `hasValidIndex`).
    fn has_valid_index(self, fafile: &str) -> NgResult<bool> {
        match self {
            MapperKind::Bwa => crate::mapper::has_valid_index(fafile),
            MapperKind::Minimap2 => crate::minimap2::has_valid_index(fafile),
        }
    }

    /// Build the index for `fafile` (dispatches `createIndex`).
    fn create_index(self, fafile: &str) -> NgResult<()> {
        match self {
            MapperKind::Bwa => crate::mapper::create_index(fafile),
            MapperKind::Minimap2 => crate::minimap2::create_index(fafile),
        }
    }

    /// Map `interleaved` reads against `ref_index`, writing SAM to `out_sam` (dispatches
    /// `callMapper`).
    fn call_mapper(
        self,
        ref_index: &str,
        rs: &ReadSet,
        extra_args: &[String],
        out_sam: &Path,
        total_reads: Option<u64>,
        temp: &crate::tempfiles::TempFiles,
    ) -> NgResult<()> {
        match self {
            MapperKind::Bwa => {
                crate::mapper::call_mapper(ref_index, rs, extra_args, out_sam, total_reads)
            }
            // minimap2 has no progress bar in the Haskell implementation, so the count is unused.
            MapperKind::Minimap2 => {
                crate::minimap2::call_mapper(ref_index, rs, extra_args, out_sam, temp)
            }
        }
    }
}

/// The outcome of running a (block) statement, mirroring `BlockStatus`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BlockStatus {
    Ok,
    Discarded,
    Continued,
}

impl Interpreter {
    /// Mid-run temp-file garbage collection (mirrors `gcTemps` in `Interpret.hs`). Run before
    /// each top-level statement, it removes every temporary file this run created that is no
    /// longer referenced by any live global variable — freeing intermediate disk space as soon
    /// as a value goes out of scope (e.g. an unassigned `preprocess` result, or a variable that
    /// has been reassigned). Removal goes through `remove_if_temporary`, so it respects
    /// `--keep-temporary-files` and only touches files this run actually created. This is
    /// disk-usage only: every reclaimed file is provably dead, so output is unchanged.
    fn gc_temps(&self) {
        crate::output::debug(0, "Running garbage collection.");
        let active: std::collections::HashSet<std::path::PathBuf> =
            self.env.values().flat_map(|v| v.backing_files()).collect();
        let garbage: Vec<std::path::PathBuf> = self
            .temp_files
            .created_files()
            .into_iter()
            .filter(|f| !active.contains(f))
            .collect();
        for f in &garbage {
            self.temp_files.remove_if_temporary(f);
        }
    }

    fn interpret_top(&mut self, e: &Expression) -> NgResult<()> {
        match e {
            Expression::Assignment(Variable(var), val) => {
                let v = self.interpret_top_value(val)?;
                self.env.insert(var.clone(), v);
                Ok(())
            }
            Expression::FunctionCall(f, expr, args, block) => {
                self.interpret_function(f, expr, args, block.as_ref())?;
                Ok(())
            }
            Expression::Condition(c, t_branch, f_branch) => {
                let cond = self.interpret_top_value(c)?;
                match cond {
                    NGLessObject::Bool(true) => self.interpret_top(t_branch),
                    NGLessObject::Bool(false) => self.interpret_top(f_branch),
                    other => Err(NgError::script(format!(
                        "interpreting if condition: expected a boolean, got {other:?}"
                    ))),
                }
            }
            Expression::Sequence(es) => {
                for e in es {
                    self.interpret_top(e)?;
                }
                Ok(())
            }
            other => Err(NgError::should_not_occur(format!(
                "Unexpected top level statement: {other:?}"
            ))),
        }
    }

    /// Evaluate an expression outside a block. Unlike [`interpret_expr`](Self::interpret_expr),
    /// which only handles pure functions, this also runs the (side-effecting) function calls
    /// nested anywhere in the expression: in a list, as an operand, as the object of a method
    /// call (`fastq('a.fq').name()`) or as an indexed value (`[samfile('a.sam')][0]`).
    fn interpret_top_value(&mut self, e: &Expression) -> NgResult<NGLessObject> {
        match e {
            Expression::FunctionCall(f, expr, args, block) => {
                self.interpret_function(f, expr, args, block.as_ref())
            }
            Expression::ListExpression(es) => {
                let mut out = Vec::with_capacity(es.len());
                for e in es {
                    out.push(self.interpret_top_value(e)?);
                }
                Ok(NGLessObject::List(out))
            }
            Expression::UnaryOp(op, v) => {
                let v = self.interpret_top_value(v)?;
                eval_unary(*op, &v)
            }
            Expression::BinaryOp(op, a, b) => {
                let a = self.interpret_top_value(a)?;
                let b = self.interpret_top_value(b)?;
                eval_binary(*op, &a, &b)
            }
            Expression::IndexExpression(expr, ix) => {
                let v = self.interpret_top_value(expr)?;
                self.eval_indexed(&v, expr, ix, None)
            }
            Expression::MethodCall(met, self_e, arg, args) => {
                let self_v = self.interpret_top_value(self_e)?;
                let arg_v = match arg {
                    Some(a) => Some(self.interpret_top_value(a)?),
                    None => None,
                };
                let mut argvs = Vec::new();
                for (Variable(v), e) in args {
                    argvs.push((v.clone(), self.interpret_top_value(e)?));
                }
                execute_method(met, &self_v, arg_v.as_ref(), &argvs)
            }
            _ => self.interpret_expr(e),
        }
    }

    /// Evaluate a pure expression. `overlay` is an optional read-write block variable that
    /// shadows the (read-only) global environment, used while interpreting a block body.
    fn eval(
        &self,
        e: &Expression,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<NGLessObject> {
        match e {
            Expression::Lookup(_, Variable(v)) => {
                if let Some((name, value)) = overlay {
                    if name == v {
                        return Ok(value.clone());
                    }
                }
                // Type checking guarantees that `v` is assigned somewhere before this point, so a
                // missing value means its assignment is in an `if` branch that was not taken.
                self.env.get(v).cloned().ok_or_else(|| {
                    NgError::script(format!(
                        "Variable `{v}` was used before being assigned a value: it is only \
                         assigned inside an `if` branch that was not executed."
                    ))
                })
            }
            Expression::BuiltinConstant(Variable(v)) => match v.as_str() {
                "STDIN" => Ok(NGLessObject::String("/dev/stdin".into())),
                "STDOUT" => Ok(NGLessObject::String("/dev/stdout".into())),
                "ARGV" => Ok(NGLessObject::List(
                    self.argv
                        .iter()
                        .cloned()
                        .map(NGLessObject::String)
                        .collect(),
                )),
                "__VOID" => Ok(NGLessObject::Void),
                other => Err(NgError::should_not_occur(format!(
                    "Unknown builtin constant '{other}': it should not have been accepted."
                ))),
            },
            Expression::ConstStr(s) => Ok(NGLessObject::String(s.clone())),
            Expression::ConstBool(b) => Ok(NGLessObject::Bool(*b)),
            Expression::ConstSymbol(s) => Ok(NGLessObject::Symbol(s.clone())),
            Expression::ConstInt(n) => Ok(NGLessObject::Integer(*n)),
            Expression::ConstDouble(n) => Ok(NGLessObject::Double(*n)),
            Expression::UnaryOp(op, v) => {
                let v = self.eval(v, overlay)?;
                eval_unary(*op, &v)
            }
            Expression::BinaryOp(op, a, b) => {
                let a = self.eval(a, overlay)?;
                let b = self.eval(b, overlay)?;
                eval_binary(*op, &a, &b)
            }
            Expression::IndexExpression(expr, ix) => {
                let v = self.eval(expr, overlay)?;
                self.eval_indexed(&v, expr, ix, overlay)
            }
            Expression::ListExpression(es) => {
                let mut out = Vec::with_capacity(es.len());
                for e in es {
                    out.push(self.eval(e, overlay)?);
                }
                Ok(NGLessObject::List(out))
            }
            Expression::MethodCall(met, self_e, arg, args) => {
                let self_v = self.eval(self_e, overlay)?;
                let arg_v = match arg {
                    Some(a) => Some(self.eval(a, overlay)?),
                    None => None,
                };
                let mut argvs = Vec::new();
                for (Variable(v), e) in args {
                    argvs.push((v.clone(), self.eval(e, overlay)?));
                }
                execute_method(met, &self_v, arg_v.as_ref(), &argvs)
            }
            // A function call in expression position (e.g. `read_int(s)` inside an `__assert`).
            // Only pure functions are valid here; IO functions error clearly via `execute_function`.
            Expression::FunctionCall(f, expr, args, None) => {
                let expr_v = self.eval(expr, overlay)?;
                let mut argvs = Vec::new();
                for (Variable(v), e) in args {
                    argvs.push((v.clone(), self.eval(e, overlay)?));
                }
                execute_function(f, &expr_v, &argvs)
            }
            other => Err(NgError::should_not_occur(format!(
                "Expected an expression, received {other:?} (in eval)"
            ))),
        }
    }

    fn interpret_expr(&self, e: &Expression) -> NgResult<NGLessObject> {
        self.eval(e, None)
    }

    /// Index `v`, the value of `expr`, with `ix` (`expr[ix]`).
    fn eval_indexed(
        &self,
        v: &NGLessObject,
        expr: &Expression,
        ix: &Index,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<NGLessObject> {
        let indices = self.interpret_index(ix, overlay)?;
        eval_index(v, &indices, crate::values::indexed_name(expr)).map_err(|e| {
            if let (NGLessObject::List(_), IndexValue::One(_)) = (v, &indices) {
                let lno = self.cur_lno.load(Ordering::Relaxed);
                NgError::script(format!(
                    "Index access on line {lno} is invalid.\n{}",
                    e.message
                ))
            } else {
                e
            }
        })
    }

    fn interpret_index(
        &self,
        ix: &Index,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<IndexValue> {
        match ix {
            Index::One(a) => Ok(IndexValue::One(self.eval(a, overlay)?)),
            Index::Two(a, b) => {
                let a = match a {
                    Some(a) => Some(self.eval(a, overlay)?),
                    None => None,
                };
                let b = match b {
                    Some(b) => Some(self.eval(b, overlay)?),
                    None => None,
                };
                Ok(IndexValue::Two(a, b))
            }
        }
    }

    fn interpret_function(
        &mut self,
        f: &FuncName,
        expr: &Expression,
        args: &[(Variable, Expression)],
        block: Option<&Block>,
    ) -> NgResult<NGLessObject> {
        if f.0 == "preprocess" {
            return match block {
                Some(b) => {
                    // Not `interpret_expr`: the input may be a call such as `fastq(...)`.
                    let readset = self.interpret_top_value(expr)?;
                    // `__input_qc=True` (set by `qcInPreprocess`) tells preprocess to compute the
                    // per-input-file QC statistics that the loader deferred.
                    let input_qc = args.iter().any(|(Variable(k), v)| {
                        k == "__input_qc" && matches!(v, Expression::ConstBool(true))
                    });
                    // `keep_singles` (default True): when a pair loses one mate, keep the
                    // survivor as a singleton. Set `keep_singles=False` to discard it.
                    let keep_singles = match args
                        .iter()
                        .find(|(Variable(k), _)| k == "keep_singles")
                    {
                        Some((_, e)) => match self.interpret_top_value(e)? {
                            NGLessObject::Bool(v) => v,
                            other => {
                                return Err(NgError::script(format!(
                                    "preprocess argument 'keep_singles' must be a Boolean, got {other:?}"
                                )))
                            }
                        },
                        None => true,
                    };
                    // `__final_output_name` (set by `preprocessFinalOutput`): where a later
                    // `write()` will move the result, used only to pick the temporaries'
                    // compression. Evaluated tolerantly: anything but a string (or an evaluation
                    // error) just falls back to zstd temporaries.
                    let final_ofile = args
                        .iter()
                        .find(|(Variable(k), _)| k == "__final_output_name")
                        .and_then(|(_, e)| match self.interpret_top_value(e) {
                            Ok(NGLessObject::String(s)) => Some(s),
                            _ => None,
                        });
                    self.execute_preprocess(
                        &readset,
                        b,
                        input_qc,
                        keep_singles,
                        final_ofile.as_deref(),
                    )
                }
                None => Err(NgError::script("preprocess requires a block")),
            };
        }
        if f.0 == "select" {
            let expr_v = self.interpret_top_value(expr)?;
            let mut argvs = Vec::new();
            for (Variable(v), e) in args {
                argvs.push((v.clone(), self.interpret_top_value(e)?));
            }
            return match block {
                Some(b) => self.execute_select_block(&expr_v, &argvs, b),
                None => self.execute_select(&expr_v, &argvs),
            };
        }
        if block.is_some() {
            return Err(NgError::script(format!(
                "Function '{}' with a block is not implemented in this build yet.",
                f.0
            )));
        }
        let expr_v = self.interpret_top_value(expr)?;
        let mut argvs = Vec::new();
        for (Variable(v), e) in args {
            argvs.push((v.clone(), self.interpret_top_value(e)?));
        }
        // Functions that touch the filesystem need interpreter state (the temp dir);
        // the rest are pure and handled by the free `execute_function`.
        match f.0.as_str() {
            "fastq" => self.execute_fastq(&expr_v, &argvs),
            "paired" => self.execute_paired(&expr_v, &argvs),
            "group" => self.execute_group(&expr_v, &argvs),
            "load_fastq_directory" | "load_mocat_sample" => {
                self.execute_load_directory(&expr_v, &argvs)
            }
            "load_sample_list" => self.execute_load_sample_list(&expr_v),
            "load_sample_from_yaml" => self.execute_load_sample(&expr_v, &argvs),
            "discard_singles" => execute_discard_singles(&expr_v),
            "unique" => self.execute_unique(&expr_v, &argvs),
            "example" => execute_example(&expr_v, &argvs),
            "samfile" => self.execute_samfile(&expr_v, &argvs),
            "map" => self.execute_map(&expr_v, &argvs),
            "as_reads" => self.execute_as_reads(&expr_v),
            "qcstats" => self.execute_qcstats(&expr_v),
            "samtools_sort" => self.execute_samtools_sort(&expr_v, &argvs),
            "samtools_view" => self.execute_samtools_view(&expr_v, &argvs),
            "count" => self.execute_count(&expr_v, &argvs),
            "countfile" => self.execute_countfile(&expr_v),
            "mapstats" => self.execute_mapstats(&expr_v),
            "__merge_samfiles" => self.execute_merge_sams(&expr_v),
            "write" => self.execute_write(&expr_v, &argvs),
            name @ ("lock1" | "run_for_all" | "run_for_all_samples") => {
                self.execute_lock1(name, &expr_v, &argvs)
            }
            "collect" => self.execute_collect(&expr_v, &argvs),
            "__paste" => execute_paste(&expr_v, &argvs, &self.temp_files),
            "assemble" => self.execute_assemble(&expr_v, &argvs),
            "orf_find" => self.execute_orf_find(&expr_v, &argvs),
            "__check_ofile" => execute_check_ofile(&expr_v, &argvs),
            "__check_ifile" => execute_check_ifile(&expr_v, &argvs),
            "__check_index_access" => execute_check_index_access(&expr_v, &argvs),
            "__check_readset" => execute_check_readset(&expr_v, &argvs),
            "__check_count" => execute_count_check(&argvs),
            other => {
                if self
                    .external_modules
                    .iter()
                    .any(|m| m.find_command(other).is_some())
                {
                    self.execute_external_command(other, &expr_v, &argvs)
                } else {
                    execute_function(f, &expr_v, &argvs)
                }
            }
        }
    }

    /// `as_reads(mapped)`: reconstruct FASTQ reads from the SAM records (mirrors `executeReads`
    /// / `samToFastQ`). Records are grouped by read name; within a group, mates are split into
    /// pair.1/pair.2 by their flag bits and lone reads become singletons.
    fn execute_as_reads(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let (name, path) = match expr {
            NGLessObject::MappedReadSet { name, path, .. } => (name.clone(), path.clone()),
            other => {
                return Err(NgError::should_not_occur(format!(
                    "as_reads expected a mapped read set, got {other:?}"
                )))
            }
        };
        let text = read_sam_text(&path.to_string_lossy())?;
        let records = sam::parse_sam(&text)?;
        let lines: Vec<&SamLine> = records
            .iter()
            .filter_map(|r| match r {
                SamRecord::Line(l) => Some(l),
                SamRecord::Header(_) => None,
            })
            .collect();

        let (mut p1, mut p2, mut s) = (String::new(), String::new(), String::new());
        let (mut has_paired, mut has_single) = (false, false);
        let mut no_sequence: Vec<&str> = Vec::new();
        let mut i = 0;
        while i < lines.len() {
            // Group consecutive records with the same read name.
            let mut j = i + 1;
            while j < lines.len() && lines[j].qname == lines[i].qname {
                j += 1;
            }
            match as_fq(&lines[i..j]) {
                FQResult::Single(b) => {
                    s.push_str(&b);
                    has_single = true;
                }
                FQResult::Paired(a, b) => {
                    p1.push_str(&a);
                    p2.push_str(&b);
                    has_paired = true;
                }
                FQResult::None => no_sequence.push(&lines[i].qname),
            }
            i = j;
        }
        if let Some(first) = no_sequence.first() {
            crate::output::warn(
                crate::output::current_line(),
                &format!(
                    "as_reads: {} read(s) had no sequence information in the SAM/BAM file and \
                     were skipped (for example, read '{first}').",
                    no_sequence.len()
                ),
            );
        }

        let readset = match (has_paired, has_single) {
            (true, true) => {
                let enc = fastq::detect_encoding(&p1)?;
                ReadSet {
                    pairs: vec![(
                        self.write_fq_temp(&p1, enc, "reads_.1.")?,
                        self.write_fq_temp(&p2, enc, "reads_.2.")?,
                    )],
                    singletons: vec![self.write_fq_temp(&s, enc, "reads_.singles.")?],
                }
            }
            (true, false) => {
                let enc = fastq::detect_encoding(&p1)?;
                ReadSet {
                    pairs: vec![(
                        self.write_fq_temp(&p1, enc, "reads_.1.")?,
                        self.write_fq_temp(&p2, enc, "reads_.2.")?,
                    )],
                    singletons: Vec::new(),
                }
            }
            (false, true) => {
                let enc = fastq::detect_encoding(&s)?;
                ReadSet {
                    pairs: Vec::new(),
                    singletons: vec![self.write_fq_temp(&s, enc, "reads_.singles.")?],
                }
            }
            (false, false) => ReadSet {
                pairs: vec![(
                    self.write_fq_temp("", FastQEncoding::Sanger, "reads_.1.")?,
                    self.write_fq_temp("", FastQEncoding::Sanger, "reads_.2.")?,
                )],
                singletons: Vec::new(),
            },
        };
        Ok(NGLessObject::ReadSet { name, readset })
    }

    /// `count(mapped, ...)`: annotate and count mapped reads against sequence names, a GFF file or
    /// a functional map (mirrors `executeCount`). Returns a `Counts` value backed by a TSV file.
    fn execute_count(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        if let NGLessObject::List(es) = expr {
            let counted = es
                .iter()
                .map(|e| self.execute_count(e, args))
                .collect::<NgResult<Vec<_>>>()?;
            return Ok(NGLessObject::List(counted));
        }
        let (name, path, mapped_ref) = mapped_read_set(expr, "count")?;
        let opts = parse_count_opts(args, mapped_ref.as_deref(), &self.module_references())?;

        // Stream the SAM in blocks of read-name groups (mirroring the conduit pipeline) to keep
        // memory bounded. All `@SQ` headers precede the alignment records, and `perform_count`
        // needs them up front to build its annotators, so the leading blocks are grouped here
        // until the first data group appears; that block and all later ones are then parsed,
        // grouped and annotated on the worker threads (which skip the header items: a header
        // after the first alignment is not valid SAM and is ignored, as it cannot retroactively
        // change the already-built annotators).
        const BLOCK: usize = 1024;
        let mut blocks = sam::raw_sam_blocks(&path.to_string_lossy(), true, BLOCK)?;
        let mut sq_header: Vec<(String, i64)> = Vec::new();
        let mut first_data_block: Option<sam::RawSamBlock> = None;
        'headers: for block in blocks.by_ref() {
            let block = block?;
            for item in block.items(true) {
                match item? {
                    SamItem::Header(h) => {
                        if let Some(sq) = parse_sq_header(&h) {
                            sq_header.push(sq);
                        }
                    }
                    SamItem::Data(_) => {
                        first_data_block = Some(block);
                        break 'headers;
                    }
                }
            }
        }
        let groups_of = |block: sam::RawSamBlock| -> NgResult<Vec<Vec<SamLine>>> {
            let mut groups = Vec::new();
            for item in block.items(true) {
                if let SamItem::Data(g) = item? {
                    groups.push(g.into_iter().map(|(s, _)| s).collect());
                }
            }
            Ok(groups)
        };
        let all_blocks = first_data_block.map(Ok).into_iter().chain(blocks);
        let tsv =
            crate::count::perform_count_blocks(all_blocks, groups_of, &sq_header, &name, &opts)?;
        let out = self.new_temp_path("counts.", "txt")?;
        std::fs::write(&out, tsv).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write counts file: {e}"),
            )
        })?;
        Ok(NGLessObject::Counts(out))
    }

    /// `mapstats(mapped)`: summarize a mapped read set as total / aligned / unique read groups
    /// (mirrors `executeMapStats` + `samStatsC'`). Reads are grouped by name (both mates together);
    /// a group is *aligned* if any read is aligned, and *unique* if it is aligned and all its
    /// records share one reference name.
    fn execute_mapstats(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let (name, path, _) = mapped_read_set(expr, "mapstats")?;
        let (total, aligned, unique) = sam_group_stats_stream(&path.to_string_lossy())?;

        let tsv = format!("\t{name}\ntotal\t{total}\naligned\t{aligned}\nunique\t{unique}\n");
        let out = self.new_temp_path("sam_stats_", "stats")?;
        std::fs::write(&out, tsv).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write mapstats file: {e}"),
            )
        })?;
        Ok(NGLessObject::Counts(out))
    }

    /// `countfile(fname)`: reference an existing counts TSV, reordering its rows by tag (the first
    /// column) when they are not already sorted (mirrors `executeCountFile`). Leading comment lines
    /// and the sample-name header line are kept in place; only the data rows are sorted.
    fn execute_countfile(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let fname = as_string(expr, "countfile")?;
        let text = crate::compression::read_to_string(&fname)?;
        if is_tag_ordered(&text) {
            return Ok(NGLessObject::Counts(PathBuf::from(fname)));
        }
        let out = self.new_temp_path("normalized", "tsv")?;
        std::fs::write(&out, normalize_count_file(&text)).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write normalized counts file: {e}"),
            )
        })?;
        Ok(NGLessObject::Counts(out))
    }

    /// Write FASTQ text to a fresh temp file and reference it with the given encoding.
    fn write_fq_temp(
        &self,
        data: &str,
        encoding: FastQEncoding,
        prefix: &str,
    ) -> NgResult<FastQFilePath> {
        let path = self.new_temp_path(prefix, "fq")?;
        std::fs::write(&path, data).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write temp file {}: {e}", path.display()),
            )
        })?;
        Ok(FastQFilePath { encoding, path })
    }

    /// `samfile(fname [, name=, headers=])`: reference a SAM file as a mapped read set (mirrors
    /// `executeSamfile`). With `headers`, the header file is prepended to the alignments by
    /// materialising the concatenation to a temp file.
    fn execute_samfile(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let fname = as_string(expr, "samfile")?;
        let name = match lookup_arg(args, "name") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => fname.clone(),
        };
        let headers = match lookup_arg(args, "headers") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => String::new(),
        };
        if headers.is_empty() {
            return Ok(NGLessObject::MappedReadSet {
                name,
                path: PathBuf::from(fname),
                reference: None,
            });
        }
        // Sourcing `headers` then `fname` and re-emitting line-by-line is, for newline-terminated
        // files, the same as concatenating their bytes.
        let mut data = read_sam_text(&headers)?;
        data.push_str(&read_sam_text(&fname)?);
        let path = self.write_sam_temp(&data)?;
        Ok(NGLessObject::MappedReadSet {
            name,
            path,
            reference: None,
        })
    }

    /// `map(reads, fafile=/reference=, mode_all=, mapper=, block_size_megabases=, __extra_args=)`:
    /// map a read set against a reference (mirrors `executeMap`). This build supports the `bwa`
    /// and `minimap2` mappers; the `soap` mapper is not implemented. A packaged `reference=`
    /// database is resolved to its FASTA (downloading the pack if it is not already installed).
    fn execute_map(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        // Auto-comprehension: `map` over a list of read sets returns a list (mirrors the
        // `NGOList` arm of `executeMap'`).
        if let NGLessObject::List(es) = expr {
            let mapped = es
                .iter()
                .map(|e| self.execute_map(e, args))
                .collect::<NgResult<Vec<_>>>()?;
            return Ok(NGLessObject::List(mapped));
        }
        let (name, rs) = match expr {
            NGLessObject::ReadSet { name, readset } => (name.clone(), readset.clone()),
            other => {
                return Err(NgError::should_not_occur(format!(
                    "map expects ReadSet, got {other:?}"
                )))
            }
        };

        // getMapper: the requested mapper must be active (bwa always is; minimap2 requires the
        // `minimap2` import). Resolve it to a `MapperKind` for dispatch.
        let mapper = lookup_opt_string(args, "mapper").unwrap_or_else(|| "bwa".to_string());
        if !self.active_mappers.iter().any(|m| m == &mapper) {
            return Err(NgError::script(format!(
                "Requested mapper '{mapper}' is not active."
            )));
        }
        let mapper = match mapper.as_str() {
            "bwa" => MapperKind::Bwa,
            "minimap2" => MapperKind::Minimap2,
            other => {
                return Err(NgError::script(format!(
                    "map(): mapper '{other}' is not supported in this build yet (only 'bwa' and \
                     'minimap2' are)."
                )))
            }
        };

        // lookupReference: exactly one of `reference`/`fafile` (mirrors `lookupReference`).
        // A packaged `reference=` also becomes the mapped read set's `mappedRef` (used later as
        // `count`'s default annotation source), mirroring `indexReference`'s `Just r`.
        let reference = lookup_opt_string(args, "reference");
        let fafile = lookup_opt_string(args, "fafile");
        let (fafile, mapped_ref) = match (reference, fafile) {
            (None, None) => {
                return Err(NgError::script("Either reference or fafile must be passed"))
            }
            (Some(_), Some(_)) => {
                return Err(NgError::script(
                    "Reference and fafile cannot be used simmultaneously",
                ))
            }
            // A packaged `reference=` is resolved to its FASTA in the data directories; the FASTA
            // then flows through the same indexing/mapping path as `fafile=`.
            (Some(refname), None) => (self.resolve_reference(&refname)?, Some(refname)),
            (None, Some(fa)) => (self.expand_path(&fa)?, None),
        };

        let mode_all = lookup_bool(args, "mode_all", false)?;
        let mut bwa_args = lookup_string_list(args, "__extra_args")?.unwrap_or_default();
        if mode_all {
            bwa_args.push("-a".to_string());
        }
        let block_size = lookup_int(args, "block_size_megabases", 0)?;

        self.perform_map(
            mapper, &fafile, block_size, &name, &rs, &bwa_args, mapped_ref,
        )
    }

    /// Resolve a packaged `reference=` database name to its FASTA file (mirrors
    /// `ensureDataPresent`/`findDataFiles`). The reference directory is named by the user-typed
    /// name (so `sacCer3` and its alias `Saccharomyces_cerevisiae_R64-1-1` resolve to separate,
    /// independently-installed directories) and is searched for in the user data directory first,
    /// then the global one. A missing builtin reference is downloaded from the configured base URL
    /// (mirrors `installData`).
    fn resolve_reference(&self, refname: &str) -> NgResult<String> {
        let paths = crate::reference::ensure_data_present(refname, &self.module_references())?;
        paths
            .fa_file
            .ok_or_else(|| NgError::script(format!("Could not find reference '{refname}'.")))
    }

    /// The reference databases contributed by all loaded external modules (mirrors
    /// `concatMap modReferences . ngleLoadedModules`), consulted when resolving a `reference=<name>`.
    fn module_references(&self) -> Vec<crate::external_modules::ExternalReference> {
        self.external_modules
            .iter()
            .flat_map(|m| m.references.iter().cloned())
            .collect()
    }

    /// Run an external-module command function (mirrors `executeCommand`): encode the unnamed input
    /// argument and the named arguments onto the command line, run the module's executable with the
    /// module environment, and decode the result.
    fn execute_external_command(
        &self,
        funcname: &str,
        input: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        // Locate the module + command (cloned to release the borrow on `self`).
        let (module_dir, cmd) = self
            .external_modules
            .iter()
            .find_map(|m| m.find_command(funcname).map(|c| (m.dir.clone(), c.clone())))
            .ok_or_else(|| {
                NgError::should_not_occur(format!("Call to undefined function {funcname}."))
            })?;

        let mut cmdline: Vec<String> = self.encode_command_arg(&cmd.arg1, Some(input))?;
        for a in &cmd.additional {
            let value = lookup_arg(args, &a.name);
            cmdline.extend(self.encode_command_arg(a, value)?);
        }

        // A non-void return adds a `--name=<tempfile>` output argument.
        let out_file = match cmd.ret.rtype {
            NGLType::Void => None,
            _ => {
                let ext = if cmd.ret.extension.is_empty() {
                    "out"
                } else {
                    &cmd.ret.extension
                };
                let path = self.new_temp_path("eout_", ext)?;
                std::fs::write(&path, b"").ok();
                let p = path.to_string_lossy().into_owned();
                cmdline.push(format!("--{}={p}", cmd.ret.name));
                Some(p)
            }
        };

        let exe = module_dir.join(&cmd.arg0);
        let output = std::process::Command::new(&exe)
            .args(&cmdline)
            .envs(crate::external_modules::module_env(
                &module_dir,
                self.temp_files.dir(),
            ))
            .output()
            .map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Error running command for function {funcname}: {e}"),
                )
            })?;
        if !output.status.success() {
            return Err(NgError::new(
                NgErrorType::SystemError,
                format!(
                    "Error running command for function {funcname}\n\t{}\n\tstdout='{}'\n\tstderr='{}'",
                    crate::errors::describe_exit(&output.status),
                    String::from_utf8_lossy(&output.stdout),
                    String::from_utf8_lossy(&output.stderr),
                ),
            ));
        }

        let group_name = match input {
            NGLessObject::ReadSet { name, .. } => name.clone(),
            NGLessObject::MappedReadSet { name, .. } => name.clone(),
            _ => String::new(),
        };
        match (out_file, &cmd.ret.rtype) {
            (None, _) => Ok(NGLessObject::Void),
            (Some(p), NGLType::Counts) => Ok(NGLessObject::Counts(PathBuf::from(p))),
            (Some(p), NGLType::MappedReadSet) => Ok(NGLessObject::MappedReadSet {
                name: group_name,
                path: PathBuf::from(p),
                reference: None,
            }),
            (Some(p), NGLType::SequenceSet) => Ok(NGLessObject::SequenceSet(p)),
            (Some(_), other) => Err(NgError::should_not_occur(format!(
                "Not implemented (ExternalModules.hs:executeCommand commandReturnType = {other:?})"
            ))),
        }
    }

    /// Encode one command argument onto the command line (mirrors `encodeArgument`).
    fn encode_command_arg(
        &self,
        arg: &crate::external_modules::CommandArg,
        value: Option<&NGLessObject>,
    ) -> NgResult<Vec<String>> {
        use crate::external_modules::ArgKind;

        // Fall back to the declared default when no value is supplied (mirrors the `Nothing` arm).
        let owned_default = value
            .is_none()
            .then(|| arg.default.as_ref().map(default_to_object));
        let value: Option<&NGLessObject> = match value {
            Some(v) => Some(v),
            None => match &owned_default {
                Some(Some(v)) => Some(v),
                _ => {
                    if arg.required {
                        return Err(NgError::script(format!(
                            "Missing value for required argument {}.",
                            arg.name
                        )));
                    }
                    return Ok(Vec::new());
                }
            },
        };
        let value = value.unwrap();

        match arg.kind {
            ArgKind::Flag => {
                let on = matches!(value, NGLessObject::Bool(true));
                if !on {
                    Ok(Vec::new())
                } else if let Some(flags) = &arg.when_true {
                    Ok(flags.clone())
                } else {
                    Ok(vec![format!("--{}", arg.name)])
                }
            }
            ArgKind::ReadSet => self.encode_readset_files(value),
            _ => {
                let as_str = match arg.kind {
                    ArgKind::Str => {
                        let s = as_string(value, "external module")?;
                        if arg.expand_searchpath {
                            self.expand_path_or_self(&s)
                        } else {
                            s
                        }
                    }
                    ArgKind::Option => match value {
                        NGLessObject::Symbol(s) => s.clone(),
                        other => {
                            return Err(NgError::script(format!(
                                "Expected a symbol in external module, got {other:?}"
                            )))
                        }
                    },
                    ArgKind::Int => match value {
                        NGLessObject::Integer(i) => i.to_string(),
                        other => {
                            return Err(NgError::script(format!(
                                "Expected an integer in external module, got {other:?}"
                            )))
                        }
                    },
                    ArgKind::MappedReadSet => match value {
                        NGLessObject::MappedReadSet { path, .. } => {
                            self.as_mapped_file_path(&path.to_string_lossy(), &arg.file_info)?
                        }
                        other => {
                            return Err(NgError::script(format!(
                                "Expected a mapped read set in external module, got {other:?}"
                            )))
                        }
                    },
                    ArgKind::Counts => match value {
                        NGLessObject::Counts(p) => self
                            .adjust_compression(&arg.file_info, p.to_string_lossy().into_owned())?,
                        other => {
                            return Err(NgError::script(format!(
                                "Expected counts in external module, got {other:?}"
                            )))
                        }
                    },
                    _ => unreachable!("flag/readset handled above"),
                };
                Ok(if arg.name.is_empty() {
                    vec![as_str]
                } else {
                    vec![format!("--{}={as_str}", arg.name)]
                })
            }
        }
    }

    /// Encode a read set as command-line file paths (mirrors `asFilePaths`): the paired mate-1 and
    /// mate-2 files and/or the singletons are each concatenated to a temp file. With only
    /// singletons the result is `[singles]`; with pairs it is `[mate1, mate2]` (plus `[singles]`).
    fn encode_readset_files(&self, value: &NGLessObject) -> NgResult<Vec<String>> {
        let rs = match value {
            NGLessObject::ReadSet { readset, .. } => readset,
            other => {
                return Err(NgError::script(format!(
                    "Expected readset for argument in function call, got {other:?}"
                )))
            }
        };
        let concat = |files: Vec<&FastQFilePath>| -> NgResult<Option<String>> {
            if files.is_empty() {
                return Ok(None);
            }
            let out = self.new_temp_path("module_in_", "fq")?;
            let o = out.to_string_lossy().into_owned();
            write_fq_files(&files, &o, false, &self.temp_files)?;
            Ok(Some(o))
        };
        let fq1 = concat(rs.pairs.iter().map(|(a, _)| a).collect())?;
        let fq2 = concat(rs.pairs.iter().map(|(_, b)| b).collect())?;
        let fq3 = concat(rs.singletons.iter().collect())?;
        match (fq1, fq2, fq3) {
            (None, None, Some(f)) => Ok(vec![f]),
            (Some(f1), Some(f2), None) => Ok(vec![f1, f2]),
            (Some(f1), Some(f2), Some(f3)) => Ok(vec![f1, f2, f3]),
            _ => Err(NgError::script(
                "Malformed input argument to external module",
            )),
        }
    }

    /// Materialise a mapped read set as a file path for a module argument, converting between
    /// SAM/BAM and adjusting compression as the declared `filetype` requires (mirrors the
    /// `NGOMappedReadSet` case of `asFilePaths`).
    fn as_mapped_file_path(
        &self,
        path: &str,
        file_info: &Option<crate::external_modules::FileType>,
    ) -> NgResult<String> {
        use crate::external_modules::FileTypeBase;
        let ft = match file_info {
            None => return Ok(path.to_string()),
            Some(ft) => ft,
        };
        match ft.base {
            FileTypeBase::Sam => self.as_sam_file(path, file_info),
            FileTypeBase::Bam => self.as_bam_file(path),
            FileTypeBase::SamOrBam => self.adjust_compression(file_info, path.to_string()),
            _ => Err(NgError::script("Unexpected combination of arguments")),
        }
    }

    /// As a (possibly compressed) SAM file (mirrors `asSamFile`): a `.bam` input is converted to
    /// SAM; otherwise its compression is adjusted for the module.
    fn as_sam_file(
        &self,
        path: &str,
        file_info: &Option<crate::external_modules::FileType>,
    ) -> NgResult<String> {
        if path.ends_with(".bam") {
            let out = self.new_temp_path("external_sam_", "sam")?;
            crate::samtools::convert_bam_to_sam(Path::new(path), &out)?;
            Ok(out.to_string_lossy().into_owned())
        } else {
            self.adjust_compression(file_info, path.to_string())
        }
    }

    /// As a BAM file (mirrors `asBamFile`): a `.bam` input passes through, a `.sam[.gz|.bz2|.zst|
    /// .zstd|.xz]` input is converted to BAM, and anything else passes through unchanged.
    fn as_bam_file(&self, path: &str) -> NgResult<String> {
        let is_sam = path.ends_with(".sam")
            || path.ends_with(".sam.gz")
            || path.ends_with(".sam.bz2")
            || path.ends_with(".sam.zst")
            || path.ends_with(".sam.zstd")
            || path.ends_with(".sam.xz");
        if path.ends_with(".bam") || !is_sam {
            Ok(path.to_string())
        } else {
            let out = self.new_temp_path("external_bam_", "bam")?;
            crate::samtools::convert_sam_to_bam(Path::new(path), &out)?;
            Ok(out.to_string_lossy().into_owned())
        }
    }

    /// Adjust a file's compression for a module argument (mirrors `adjustCompression`): a file the
    /// module cannot read in its current compression (per `can_gzip`/`can_bzip2`) is decompressed
    /// to a temp file; an uncompressed or already-acceptable file passes through unchanged.
    fn adjust_compression(
        &self,
        file_info: &Option<crate::external_modules::FileType>,
        path: String,
    ) -> NgResult<String> {
        use crate::compression::{detect, Compress};
        let ft = match file_info {
            Some(ft) => ft,
            None => return Ok(path),
        };
        Ok(match detect(&path) {
            Compress::None => path,
            Compress::Gzip if ft.can_gzip => path,
            Compress::Bzip2 if ft.can_bzip2 => path,
            _ => self.uncompress_file(&path)?,
        })
    }

    /// Decompress a file to a temp file, preserving its logical extension (mirrors
    /// `uncompressFile`).
    fn uncompress_file(&self, path: &str) -> NgResult<String> {
        let inner = ["gz", "bz2", "zst", "zstd", "xz"]
            .iter()
            .find_map(|s| path.strip_suffix(&format!(".{s}")))
            .unwrap_or(path);
        let ext = Path::new(inner)
            .extension()
            .and_then(|e| e.to_str())
            .unwrap_or("dat");
        let out = self.new_temp_path("uncompress_", ext)?;
        let mut reader = crate::compression::open_read(path)?;
        let mut writer = std::fs::File::create(&out).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not create {}: {e}", out.display()),
            )
        })?;
        std::io::copy(&mut reader, &mut writer).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not decompress {path}: {e}"),
            )
        })?;
        Ok(out.to_string_lossy().into_owned())
    }

    /// Expand `<...>` search-path placeholders, falling back to the original string when no
    /// expansion resolves to an existing file (mirrors `fromMaybe str <$> expandPath str`).
    fn expand_path_or_self(&self, s: &str) -> String {
        for candidate in expand_path_candidates(s, &self.search_path) {
            if Path::new(&candidate).is_file() {
                return candidate;
            }
        }
        s.to_string()
    }

    /// Build (lazily) the needed bwa index(es) and map `rs` against them (mirrors `performMap`).
    /// With no block size there is a single index; otherwise the FASTA is split into blocks, each
    /// indexed and mapped, and the partial SAMs are merged (best-only).
    fn perform_map(
        &self,
        mapper: MapperKind,
        fafile: &str,
        block_size: i64,
        name: &str,
        rs: &ReadSet,
        extra_args: &[String],
        mapped_ref: Option<String>,
    ) -> NgResult<NGLessObject> {
        let refs = self.ensure_index_exists(mapper, block_size, fafile)?;
        let (path, reference) = match refs.as_slice() {
            [single] => (
                self.map_to_reference(mapper, single, rs, extra_args)?,
                single.clone(),
            ),
            blocks => {
                let mut partials = Vec::with_capacity(blocks.len());
                for b in blocks {
                    partials.push(self.map_to_reference(mapper, b, rs, extra_args)?);
                }
                (self.merge_sam_files(&partials)?, fafile.to_string())
            }
        };
        // Record mapping statistics for `qcstats({mapping})` (mirrors `outputMappedSetStatistics`).
        self.register_map_stats(&path, &reference)?;
        Ok(NGLessObject::MappedReadSet {
            name: name.to_string(),
            path,
            reference: mapped_ref,
        })
    }

    /// Compute (total, aligned, unique) read groups for a freshly-mapped SAM and record them in the
    /// mapping-stats accumulator (mirrors the `addMapOutput` in `outputMappedSetStatistics`).
    fn register_map_stats(&self, sam: &Path, reference: &str) -> NgResult<()> {
        let (total, aligned, unique) = sam_group_stats_stream(&sam.to_string_lossy())?;
        self.map_stats.lock().unwrap().push(MapInfo {
            lno: self.cur_lno.load(Ordering::Relaxed),
            input_file: sam.to_string_lossy().into_owned(),
            reference: reference.to_string(),
            total,
            aligned,
            unique,
        });
        Ok(())
    }

    /// Ensure a bwa index exists for `fafile` (or for each of its splits) and return the FASTA
    /// path(s) to map against (mirrors `ensureIndexExists`). Index creation is lock-guarded with a
    /// `<fafile>.ngless-index.lock` file so concurrent NGLess processes mapping against the same
    /// reference do not build the index on top of each other (mirrors the `withLockFile` around
    /// `createIndex`).
    fn ensure_index_exists(
        &self,
        mapper: MapperKind,
        block_size: i64,
        fafile: &str,
    ) -> NgResult<Vec<String>> {
        if block_size <= 0 {
            Ok(vec![self.ensure_one_index_exists(mapper, fafile)?])
        } else {
            let blocks = self.ensure_splits_exist(block_size, fafile)?;
            let mut out = Vec::with_capacity(blocks.len());
            for b in &blocks {
                out.push(self.ensure_one_index_exists(mapper, b)?);
            }
            Ok(out)
        }
    }

    /// Build the index for a single FASTA under a lock if it is missing, rechecking once the lock is
    /// held (mirrors `ensureIndexExists 0`: the index may have been built by another process while
    /// we waited for the lock). Returns the FASTA path actually mapped against: if a valid index is
    /// already present next to `fafile`, it is used in place; otherwise the index is built at the
    /// `--index-path`-redirected location (with a symlink back to the original FASTA), and that
    /// path is returned.
    fn ensure_one_index_exists(&self, mapper: MapperKind, fafile: &str) -> NgResult<String> {
        // Mirrors `ensureIndexExists 0`: check the *original* location first, so a reference that
        // already carries its index is used in place even when `--index-path` is set.
        if mapper.has_valid_index(fafile)? {
            return Ok(fafile.to_string());
        }
        let fafile = self.get_index_output(true, fafile)?;
        let params = LockParameters {
            lock_fname: PathBuf::from(format!("{fafile}.ngless-index.lock")),
            max_age: Duration::from_secs(36 * 3600),
            when_exists: WhenExistsStrategy::IfLockedRetry {
                nr_retries: 37 * 60,
                time_between: Duration::from_secs(60),
            },
            mtime_update: true,
        };
        with_lock_file(params, || {
            // Recheck under the lock: the index may have been created while we slept.
            if !mapper.has_valid_index(&fafile)? {
                mapper.create_index(&fafile)?;
            }
            Ok(())
        })?;
        Ok(fafile)
    }

    /// Resolve where a reference's index should be stored (mirrors `getIndexOutput`). When the
    /// `--index-path`/`index-path` config option is set and `fafile` is not already inside that
    /// directory, the index is mirrored into `<index-dir>/<absolute-fafile-without-leading-slash>`:
    /// the parent directory is created and, when `create_link` is set, a symlink to the original
    /// FASTA is placed at the mirrored path so the mapper can build its index next to it. Otherwise
    /// `fafile` is returned unchanged.
    fn get_index_output(&self, create_link: bool, fafile: &str) -> NgResult<String> {
        let index_dir = match &crate::configuration::global().index_store_path {
            Some(d) if !d.is_empty() => d.clone(),
            _ => return Ok(fafile.to_string()),
        };
        // `not (fafile isSubPath index_dir)`: if the FASTA already lives under the index directory,
        // it is used in place.
        if is_sub_path(fafile, &index_dir) {
            return Ok(fafile.to_string());
        }
        let abs = make_absolute(fafile);
        let abs_str = abs.to_string_lossy();
        // `dropSlash`: strip all leading slashes so the absolute path joins *under* the index dir.
        let rel = abs_str.trim_start_matches('/');
        let target = Path::new(&index_dir).join(rel);
        if let Some(parent) = target.parent() {
            std::fs::create_dir_all(parent).map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!(
                        "Could not create index directory '{}': {e}",
                        parent.display()
                    ),
                )
            })?;
        }
        if create_link {
            #[cfg(unix)]
            match std::os::unix::fs::symlink(&abs, &target) {
                Ok(()) => {}
                // Mirrors `catchIOError … isAlreadyExistsError`: an existing link is fine.
                Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {}
                Err(e) => {
                    return Err(NgError::new(
                        NgErrorType::SystemError,
                        format!("Could not create index symlink '{}': {e}", target.display()),
                    ))
                }
            }
        }
        Ok(target.to_string_lossy().into_owned())
    }

    /// Map `rs` against one indexed reference, returning the SAM temp file (mirrors
    /// `mapToReference`). The reads are interleaved and streamed to the mapper on stdin.
    fn map_to_reference(
        &self,
        mapper: MapperKind,
        ref_index: &str,
        rs: &ReadSet,
        extra_args: &[String],
    ) -> NgResult<PathBuf> {
        let out = self.new_temp_path("mapped_", "sam")?;
        let total_reads = self.readset_total_seqs(rs);
        mapper.call_mapper(
            ref_index,
            rs,
            extra_args,
            &out,
            total_reads,
            &self.temp_files,
        )?;
        Ok(out)
    }

    /// Split `fafile` into block-sized FASTA chunks if not already done, returning the chunk paths
    /// (mirrors `ensureSplitsExist`). A `.done` receipt file records completion so repeated runs
    /// reuse existing splits.
    fn ensure_splits_exist(&self, block_size: i64, fafile: &str) -> NgResult<Vec<String>> {
        // The split chunks live alongside the `--index-path`-redirected FASTA (mirrors
        // `getIndexOutput False` in `ensureSplitsExist`), but their base name still derives from the
        // *original* FASTA (`takeBaseName fafile`), and the split itself reads the original file.
        let redirected = self.get_index_output(false, fafile)?;
        let p = Path::new(fafile);
        let pr = Path::new(&redirected);
        let stem = p
            .file_stem()
            .map(|s| s.to_string_lossy().to_string())
            .unwrap_or_default();
        let base_name = format!("{stem}.splits_{block_size}m");
        let ofa_base = match pr.parent() {
            Some(dir) if !dir.as_os_str().is_empty() => {
                dir.join(&base_name).to_string_lossy().to_string()
            }
            _ => base_name.clone(),
        };
        let receipt = format!("{ofa_base}.done");
        if Path::new(&receipt).exists() {
            // Reuse: collect the existing `<base>.*.fna` chunks, sorted lexicographically (as
            // Haskell's `sort . namesMatching` does).
            let dir = pr.parent().filter(|d| !d.as_os_str().is_empty());
            let prefix = format!("{base_name}.");
            let mut found = Vec::new();
            let read_dir = match dir {
                Some(d) => std::fs::read_dir(d),
                None => std::fs::read_dir("."),
            }
            .map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not list split directory: {e}"),
                )
            })?;
            for entry in read_dir.flatten() {
                let fname = entry.file_name().to_string_lossy().to_string();
                if fname.starts_with(&prefix) && fname.ends_with(".fna") {
                    let full = match dir {
                        Some(d) => d.join(&fname).to_string_lossy().to_string(),
                        None => fname.clone(),
                    };
                    found.push(full);
                }
            }
            found.sort();
            return Ok(found);
        }
        // Guard the (expensive) split with a lock so concurrent processes splitting the same
        // reference do not stomp on each other (mirrors the `withLockFile` in `splitFASTA`).
        let params = LockParameters {
            lock_fname: PathBuf::from(format!("{fafile}.{block_size}m.split.lock")),
            max_age: Duration::from_secs(36 * 3000),
            when_exists: WhenExistsStrategy::IfLockedRetry {
                nr_retries: 120,
                time_between: Duration::from_secs(60),
            },
            mtime_update: true,
        };
        let splits = with_lock_file(params, || split_fasta(block_size, fafile, &ofa_base))?;
        std::fs::write(
            &receipt,
            format!("FASTA file '{fafile}' split into blocks of {block_size} megabases.\n"),
        )
        .map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write split receipt {receipt}: {e}"),
            )
        })?;
        Ok(splits)
    }

    /// Merge partial SAM files from block mapping, keeping the best alignment(s) per read (mirrors
    /// `mergeSamFiles` + `mergeSAMGroups MSBestOnly`). Headers from every partial are preserved.
    fn merge_sam_files(&self, partials: &[PathBuf]) -> NgResult<PathBuf> {
        let out = self.new_temp_path("selected_", "sam")?;
        merge_sam_files_to(partials, &out, &self.temp_files)?;
        Ok(out)
    }

    /// `__merge_samfiles([f1, f2, ...])`: merge several SAM files into one mapped read set
    /// (mirrors `executeMergeSams`). The argument is a list of file paths; merging keeps the
    /// headers from every input and resolves per-read-name groups best-only.
    fn execute_merge_sams(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let files = match expr {
            NGLessObject::List(items) => items
                .iter()
                .map(|o| match o {
                    NGLessObject::String(s) => Ok(PathBuf::from(s)),
                    other => Err(NgError::script(format!(
                        "__merge_samfiles: expected a string, got {other:?}"
                    ))),
                })
                .collect::<NgResult<Vec<_>>>()?,
            other => {
                return Err(NgError::script(format!(
                    "Wrong argument for internal function __merge_samfiles: {other:?}"
                )))
            }
        };
        let path = self.merge_sam_files(&files)?;
        Ok(NGLessObject::MappedReadSet {
            name: "test".to_string(),
            path,
            reference: None,
        })
    }

    /// Resolve a FASTA path through the search path, expanding `<references>`-style placeholders
    /// (mirrors `expandPath` + `indexReference`). Errors if no candidate exists on disk.
    fn expand_path(&self, fbase: &str) -> NgResult<String> {
        for candidate in expand_path_candidates(fbase, &self.search_path) {
            if Path::new(&candidate).exists() {
                return Ok(candidate);
            }
        }
        Err(NgError::new(
            NgErrorType::DataError,
            format!("Could not find FASTA file: {fbase}"),
        ))
    }

    /// `select(mapped, keep_if=/drop_if=)` (call form, mirrors `executeSelect`): apply the
    /// conditions per read-name group, reinjecting sequence where a kept mate lost it, and write
    /// the surviving lines (with headers preserved) to a fresh SAM temp file.
    fn execute_select(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let (name, path, reference) = mapped_read_set(expr, "select")?;
        let paired = lookup_bool(args, "paired", true)?;
        let keep_if = lookup_symbol_list(args, "keep_if");
        let drop_if = lookup_symbol_list(args, "drop_if");
        let cond = select::parse_conditions(&keep_if, &drop_if)?;
        let outpath = self.new_temp_path("selected_", "sam")?;
        let mut out = sam_temp_writer(&outpath)?;
        // Parse, group and render blocks of SAM items to their output bytes in parallel, writing
        // the rendered blocks in input order (`par_for_each_ordered`); this thread only cuts the
        // input into blocks that never split a read group. The per-group work (`apply_conditions`
        // + reinjection) is pure, so the output is byte-identical at any `--jobs` count (mirrors
        // the `ncap-1` parallel select in `Interpret.hs`). Headers, which precede the data groups
        // in the stream, are rendered verbatim by the same map, preserving their position.
        let n_threads = crate::parallel::n_threads();
        const BLOCK: usize = 1024;
        let render = |block: NgResult<sam::RawSamBlock>| -> NgResult<Vec<u8>> {
            let block = block?;
            let mut buf = Vec::new();
            for item in block.items(paired) {
                match item? {
                    SamItem::Header(line) => {
                        buf.extend_from_slice(line.as_bytes());
                        buf.push(b'\n');
                    }
                    SamItem::Data(group) => {
                        let filtered = select::apply_conditions(&cond, group.clone());
                        for line in reinject_call(&group, filtered)? {
                            buf.extend_from_slice(line.as_bytes());
                            buf.push(b'\n');
                        }
                    }
                }
            }
            Ok(buf)
        };
        crate::parallel::par_for_each_ordered(
            sam::raw_sam_blocks(&path.to_string_lossy(), paired, BLOCK)?,
            n_threads,
            render,
            |bytes| out.write_all(&bytes?).map_err(sam_write_err),
        )?;
        out.flush().map_err(sam_write_err)?;
        Ok(NGLessObject::MappedReadSet {
            name,
            path: outpath,
            reference,
        })
    }

    /// `select(mapped) using |mr|: ...` (block form, mirrors `executeSelectWBlock`): run the block
    /// on every read-name group, re-encode the surviving (reinjected) records, and write the
    /// result — with leading headers preserved — to a fresh SAM temp file.
    fn execute_select_block(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
        block: &Block,
    ) -> NgResult<NGLessObject> {
        let (name, path, reference) = mapped_read_set(expr, "select")?;
        let paired = lookup_bool(args, "paired", true)?;
        let var = &block.variable.0;
        // `.sam.zst` => `StreamWriter` compresses with zstd on a background thread (mirroring
        // Haskell's `block_selected_*.sam.zstd`). All consumers read it back transparently:
        // internal readers via `group_sam_stream`/`read_sam_text` (`open_read`), samtools via the
        // `samtools_input` decompression shim, and `write` via `copy_fastq`.
        let outpath = self.new_temp_path("selected_", "sam.zst")?;
        let mut out =
            crate::compression::StreamWriter::create_intermediate(&outpath.to_string_lossy())?;
        // As in `execute_select`: blocks of read groups are parsed, run through the user block and
        // rendered on the worker threads; the rendered bytes are written in input order, so the
        // output does not depend on `--jobs`.
        let n_threads = crate::parallel::n_threads();
        const BLOCK: usize = 1024;
        let render = |sblock: NgResult<sam::RawSamBlock>| -> NgResult<Vec<u8>> {
            let sblock = sblock?;
            let mut buf = Vec::new();
            for item in sblock.items(paired) {
                match item? {
                    SamItem::Header(line) => {
                        buf.extend_from_slice(line.as_bytes());
                        buf.push(b'\n');
                    }
                    SamItem::Data(group) => {
                        let group_lines: Vec<SamLine> = group.into_iter().map(|(s, _)| s).collect();
                        let (status, value) = self.interpret_block_stmt(
                            var,
                            NGLessObject::MappedRead(group_lines.clone()),
                            &block.body,
                        )?;
                        if status == BlockStatus::Discarded {
                            continue;
                        }
                        let rs = match value {
                            NGLessObject::MappedRead(rs) => rs,
                            other => {
                                return Err(NgError::should_not_occur(format!(
                                "Expected variable {var} to contain a mapped read, got {other:?}"
                            )))
                            }
                        };
                        if rs.is_empty() {
                            continue;
                        }
                        for l in select::reinject_sequences(&group_lines, &rs)? {
                            buf.extend_from_slice(encode_sam_line(&l).as_bytes());
                            buf.push(b'\n');
                        }
                    }
                }
            }
            Ok(buf)
        };
        crate::parallel::par_for_each_ordered(
            sam::raw_sam_blocks(&path.to_string_lossy(), paired, BLOCK)?,
            n_threads,
            render,
            |bytes| out.write_chunk(&bytes?),
        )?;
        out.finish()?;
        Ok(NGLessObject::MappedReadSet {
            name,
            path: outpath,
            reference,
        })
    }

    /// Give samtools a file it can read natively. samtools handles `.sam`, `.bam` and gzipped
    /// SAM, but not zstd/bzip2/xz; for those we decompress to a plain SAM temp first.
    fn samtools_input(&self, path: &Path) -> NgResult<PathBuf> {
        let s = path.to_string_lossy().to_string();
        match crate::compression::detect(&s) {
            crate::compression::Compress::Zstd
            | crate::compression::Compress::Bzip2
            | crate::compression::Compress::Xz => {
                let text = read_sam_text(&s)?;
                self.write_sam_temp(&text)
            }
            _ => Ok(path.to_path_buf()),
        }
    }

    /// Write SAM text to a fresh temp file and return its path.
    fn write_sam_temp(&self, data: &str) -> NgResult<PathBuf> {
        let path = self.new_temp_path("selected_", "sam")?;
        std::fs::write(&path, data).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write temp file {}: {e}", path.display()),
            )
        })?;
        Ok(path)
    }

    /// `samtools_sort(mapped, by={coordinate|name})` (from the `samtools` module, mirrors
    /// `executeSort`). The result is materialised as a sorted SAM temp file; `write` later
    /// converts it to BAM if the output filename asks for it.
    fn execute_samtools_sort(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let (name, path, reference) = mapped_read_set(expr, "samtools_sort")?;
        let by_name = match lookup_symbol(args, "by", "coordinate")?.as_str() {
            "coordinate" => false,
            "name" => true,
            other => {
                return Err(NgError::should_not_occur(format!(
                    "Check failed. No samtool_sort option: {other}"
                )))
            }
        };
        // `sortOFormat` (a transform) injects `__output_bam=True` when the result feeds only a BAM
        // `write`; sorting straight to BAM avoids a second SAM→BAM conversion pass (extra `@PG`).
        let out_bam = matches!(
            lookup_arg(args, "__output_bam"),
            Some(NGLessObject::Bool(true))
        );
        let oformat = if out_bam { "bam" } else { "sam" };
        let input = self.samtools_input(&path)?;
        let out = self.new_temp_path("sorted_", oformat)?;
        let temp_prefix = self.new_temp_path("samtools_sort_temp", "tmp")?;
        crate::samtools::sort(&input, &out, oformat, by_name, &temp_prefix)?;
        Ok(NGLessObject::MappedReadSet {
            name,
            path: out,
            reference,
        })
    }

    /// `samtools_view(mapped, bed_file=...)` (from the `samtools` module, mirrors `executeView`):
    /// keep only records overlapping the BED regions, materialised as a SAM temp file.
    fn execute_samtools_view(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let (name, path, reference) = mapped_read_set(expr, "samtools_view")?;
        let bed = match lookup_arg(args, "bed_file") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => {
                return Err(NgError::script(
                    "samtools_view: `bed_file` (a string) is required",
                ))
            }
        };
        let input = self.samtools_input(&path)?;
        let out = self.new_temp_path("subset_", "sam")?;
        crate::samtools::view_bed(&input, &bed, &out, "sam")?;
        Ok(NGLessObject::MappedReadSet {
            name,
            path: out,
            reference,
        })
    }

    /// `write(...)`: dispatch on the value type (mirrors `executeWrite`). Read sets and counts are
    /// handled by the free helpers; mapped read sets may need samtools for BAM conversion, which
    /// needs the interpreter's temp dir, hence this lives on the interpreter.
    fn execute_write(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        // The `writeToMove` transform injects `__can_move=True` when the value being written is dead
        // afterwards, allowing the backing temp file to be moved (renamed) instead of copied.
        let can_move = matches!(
            lookup_arg(args, "__can_move"),
            Some(NGLessObject::Bool(true))
        );
        if let NGLessObject::MappedReadSet { path, .. } = expr {
            let ofile = match lookup_arg(args, "ofile") {
                Some(NGLessObject::String(s)) => s.clone(),
                _ => {
                    return Err(NgError::script(
                        "write: argument `ofile` (a string) is required",
                    ))
                }
            };
            // An explicit `format={sam|bam}` symbol overrides the filename-based inference
            // (mirrors `woFormat opts` taking precedence over `guessFormat` in Haskell).
            let format = match lookup_arg(args, "format") {
                None => None,
                Some(NGLessObject::Symbol(s)) => Some(s.clone()),
                Some(other) => {
                    return Err(NgError::script(format!(
                        "write: `format` should be a symbol, got {other:?}"
                    )))
                }
            };
            self.write_mapped_read_set(path, &ofile, format.as_deref(), can_move)?;
            return Ok(NGLessObject::String(ofile));
        }
        execute_write(
            expr,
            args,
            &self.script_text,
            self.subsample,
            can_move,
            &self.temp_files,
        )
    }

    /// `lock1`/`run_for_all`/`run_for_all_samples` (mirrors `executeLock1OrForAll`): given a list
    /// of strings (or read sets), atomically claim one entry by creating a `.lock` file in a hash
    /// directory under `ngless-locks/`, and return the claimed entry (unsanitized).
    fn execute_lock1(
        &mut self,
        funcname: &str,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let entries = match expr {
            NGLessObject::List(items) => items,
            other => {
                return Err(NgError::script(format!(
                    "Wrong argument for {funcname} (expected a list, got `{other:?}`)"
                )))
            }
        };
        if entries.is_empty() {
            return Err(NgError::new(
                NgErrorType::DataError,
                "Cannot run on empty list",
            ));
        }
        let names: Vec<String> = entries
            .iter()
            .map(entry_name)
            .collect::<NgResult<Vec<String>>>()?;
        let hash = string_arg(args, "__hash").unwrap_or_default();
        let tag = string_arg(args, "__parallel_tag")
            .or_else(|| string_arg(args, "tag"))
            .unwrap_or_default();
        let prefix = if tag.is_empty() {
            String::new()
        } else {
            format!("{tag}-")
        };
        // Check before creating any directory or claiming any lock: two entries that share a
        // sanitized name would share their `.lock`/`.finished` files (and partials).
        let sane = sanitize_entries(funcname, &names)?;
        let lockdir = self.setup_hash_directory(&prefix, "ngless-locks", &hash)?;
        let lno = self.cur_lno.load(Ordering::Relaxed);
        let (chosen, guard) = get_lock(&lockdir, &sane, lno)?;
        // Announce the claim (mirrors the `outputListLno' InfoOutput [funcname, ": Obtained lock
        // file: ..."]` line in `executeLock1OrForAll`). The lock file is keyed by the sanitized
        // entry name.
        let chosen_sane = &sane[chosen];
        crate::output::info(
            lno,
            &format!("{funcname}: Obtained lock file: '{lockdir}/{chosen_sane}.lock'"),
        );
        // Redirect this run's stats/report into a per-sample directory under `ngless-stats/`
        // (mirrors `setupHashDirectory prefix "ngless-stats" hash` + the `setReportDir` update to
        // `nConfReportDirectory`). The override is handed back to the CLI, which writes the HTML
        // report there instead of the default `<script>.output_ngless`.
        let reportbase = self.setup_hash_directory(&prefix, "ngless-stats", &hash)?;
        let reportdir = format!("{reportbase}/{chosen_sane}");
        crate::output::info(lno, &format!("Writing stats to '{reportdir}'"));
        self.report_dir_override = Some(reportdir);
        // Hold the lock for the rest of the run (mirrors keeping the `ReleaseKey`); it is released
        // when the interpreter is dropped.
        self.held_locks.push(guard);
        // Record the claim so the end-of-run drain can write its `.finished`/`.failed` marker. Use
        // the sanitized name, matching what `get_lock` checks for.
        self.claimed_locks.push(ClaimedLock {
            lockdir: lockdir.clone(),
            sane_entry: sane[chosen].clone(),
        });
        Ok(entries[chosen].clone())
    }

    /// `collect()` (mirrors `executeCollect`): append the current sample's counts as a gzipped
    /// partial file under `ngless-partials/`, and — once every needed partial is present — merge
    /// them all into `ofile`.
    fn execute_collect(
        &mut self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let path = match expr {
            NGLessObject::Counts(p) => p.clone(),
            other => {
                return Err(NgError::script(format!(
                    "collect got unexpected argument: {other:?}"
                )))
            }
        };
        let current = match lookup_arg(args, "current") {
            Some(v) => entry_name(v)?,
            None => return Err(NgError::script("current not specified in collect call")),
        };
        let allneeded: Vec<String> = match lookup_arg(args, "allneeded") {
            Some(NGLessObject::List(items)) => {
                items.iter().map(entry_name).collect::<NgResult<Vec<_>>>()?
            }
            _ => {
                return Err(NgError::script(
                    "collect() called without 'allneeded' argument",
                ))
            }
        };
        let mut ofile = string_arg(args, "ofile")
            .ok_or_else(|| NgError::script("collect arguments: ofile is required"))?;
        // Under `--subsample`, the merged output gains a literal `.subsample` suffix (mirrors the
        // `isSubsample` branch of Haskell's `executeCollect`). Note this is `.subsample`, not the
        // `.subsampled` suffix that write() appends. STDOUT is not renamed.
        if self.subsample && ofile != crate::compression::STDOUT_PATH {
            ofile.push_str(".subsample");
        }
        // `allneeded` names one partial file per entry, so it must not contain entries whose
        // partials would be the same file.
        sanitize_entries("collect", &allneeded)?;
        let hash = string_arg(args, "__hash").unwrap_or_default();
        let tag = string_arg(args, "__parallel_tag").unwrap_or_default();
        let prefix = if tag.is_empty() {
            String::new()
        } else {
            format!("{tag}-")
        };
        let hashdir = self.setup_hash_directory(&prefix, "ngless-partials", &hash)?;
        let partial_file =
            |entry: &str| format!("{hashdir}/partial.{}.tsv.gz", sanitize_path(entry));

        // Write the current sample's counts as a gzipped partial. The write is atomic (temp +
        // fsync + rename, mirroring Haskell's `moveOrCopy` of a `syncFile`d temp), so a concurrent
        // run never reads a half-written partial.
        let lno = self.cur_lno.load(Ordering::Relaxed);
        crate::output::trace(
            lno,
            &format!(
                "Collect will write partial file to {}",
                partial_file(&current)
            ),
        );
        copy_durably(&path.to_string_lossy(), &partial_file(&current))?;

        // Collect once every needed partial is present (checked in reverse, as Haskell does).
        let can_collect = allneeded
            .iter()
            .rev()
            .all(|e| Path::new(&partial_file(e)).exists());
        if can_collect {
            crate::output::trace(lno, "Can collect");
            let comment = string_arg(args, "comment");
            let auto_comments: Vec<String> = match lookup_arg(args, "auto_comments") {
                Some(NGLessObject::List(items)) => items
                    .iter()
                    .map(|i| match i {
                        NGLessObject::Symbol(s) => Ok(s.clone()),
                        other => Err(NgError::script(format!(
                            "auto_comments argument in collect() call: expected a symbol, got {other:?}"
                        ))),
                    })
                    .collect::<NgResult<Vec<String>>>()?,
                _ => Vec::new(),
            };
            let comments = build_comment(
                comment.as_deref(),
                &auto_comments,
                &self.script_text,
                Some(&hash),
            )?;
            let inputs: Vec<String> = allneeded.iter().map(|e| partial_file(e)).collect();
            crate::paste::paste_counts(
                &ofile,
                true,
                &comments,
                &allneeded,
                &inputs,
                &self.temp_files,
            )?;
            crate::output::trace(lno, &format!("Pasted into {ofile}"));
        } else {
            // Not all partials are present: this is the normal case when the parallel module is
            // driven one sample per ngless invocation. Mirrors Haskell's `executeCollect`, which
            // registers this guidance as a `FinishOkHook` so it is printed once at end-of-run (and
            // only if the run succeeds). We defer it the same way (see `finish_ok_messages`). It is
            // purely informational — `collect` still returns successfully — and emitted at `Info`
            // level, so it is suppressed by `--quiet`, matching Haskell.
            crate::output::trace(
                lno,
                &format!(
                    "Cannot collect (not all files present yet), wrote partial file to {}",
                    partial_file(&current)
                ),
            );
            self.finish_ok_messages.lock().unwrap().push(format!(
                "The collect() call at line {lno} could not be executed as there are partial \
                 results missing.\n\
                 When you use the parallel module and the collect() function,\n\
                 you typically need to run ngless *multiple times* (once per sample)!\n\n\n\
                 For more information, see \
                 https://ngless.readthedocs.io/en/latest/stdlib.html#parallel-module"
            ));
        }
        Ok(NGLessObject::Void)
    }

    /// `assemble(reads)` (mirrors `executeAssemble`): run megahit over the read set and return the
    /// resulting contigs FASTA as a sequence set. Mates and singletons are concatenated (and
    /// recompressed to gzip, which megahit accepts) into the `-1`/`-2`/`-r` inputs.
    fn execute_assemble(
        &mut self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let rs = match expr {
            NGLessObject::ReadSet { readset, .. } => readset,
            other => {
                return Err(NgError::script(format!(
                    "megahit:assemble first argument should have been readset, got '{other:?}'"
                )))
            }
        };
        // Concatenate (and gzip-recompress) a group of FASTQ files into a single temp input.
        let concat = |files: Vec<&FastQFilePath>| -> NgResult<Option<String>> {
            if files.is_empty() {
                return Ok(None);
            }
            let out = self.new_temp_path("ngless-megahit-input_", "fq.gz")?;
            let o = out.to_string_lossy().into_owned();
            write_fq_files(&files, &o, false, &self.temp_files)?;
            Ok(Some(o))
        };
        let mut cmd_args: Vec<String> = Vec::new();
        if !rs.pairs.is_empty() {
            let f1 = concat(rs.pairs.iter().map(|(a, _)| a).collect())?.unwrap();
            let f2 = concat(rs.pairs.iter().map(|(_, b)| b).collect())?.unwrap();
            cmd_args.extend(["-1".to_string(), f1, "-2".to_string(), f2]);
        }
        if let Some(f) = concat(rs.singletons.iter().collect())? {
            cmd_args.extend(["-r".to_string(), f]);
        }
        let extra = lookup_string_list(args, "__extra_megahit_args")?.unwrap_or_default();

        // megahit creates its own `megahit-output` subdirectory, so we allocate the enclosing
        // assembly directory (and a separate scratch tmp-dir) exclusively; both are registered
        // for recursive cleanup at the end of the run.
        let odir = self.temp_files.new_dir("ngless-megahit-assembly_")?;
        let odir = odir.to_string_lossy().into_owned();
        let mhtmp = self.temp_files.new_dir("ngless-megahit-tmpdir_")?;
        let mhtmp = mhtmp.to_string_lossy().into_owned();
        let megahit = std::env::var("NGLESS_MEGAHIT_BIN").unwrap_or_else(|_| "megahit".to_string());
        // megahit's result is thread-count dependent, so the contigs are only reproducible with
        // the same thread count; ngless defaults to a single thread (`--jobs 1`), keeping the
        // default reproducible, and honours `--jobs N` when the user opts in (mirrors
        // `--num-cpu-threads` in `Assemble.hs`).
        cmd_args.extend([
            "-o".to_string(),
            format!("{odir}/megahit-output"),
            "--num-cpu-threads".to_string(),
            crate::parallel::n_threads().to_string(),
            "--tmp-dir".to_string(),
            mhtmp,
        ]);
        cmd_args.extend(extra);
        run_subprocess(&megahit, &cmd_args, "megahit")?;
        Ok(NGLessObject::SequenceSet(format!(
            "{odir}/megahit-output/final.contigs.fa"
        )))
    }

    /// `orf_find(seqset, is_metagenome=, prots_out=, ...)` (mirrors `executeORFFind`): run prodigal
    /// gene prediction and return the predicted-genes (nucleotide) FASTA filename.
    fn execute_orf_find(
        &mut self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let fp = match expr {
            NGLessObject::SequenceSet(f) | NGLessObject::Filename(f) | NGLessObject::String(f) => {
                f.clone()
            }
            other => {
                return Err(NgError::script(format!(
                    "orf_find first argument should have been sequenceset, got '{other:?}'"
                )))
            }
        };
        let is_metagenome = lookup_bool(args, "is_metagenome", false)?;
        let coords_out = string_arg(args, "coords_out");
        let aa_out = string_arg(args, "prots_out");
        let include_fragments = lookup_bool(args, "include_fragments", true)?;

        let dnaout = self.new_temp_path("gene_predict_", "fna")?;
        let dnaout = dnaout.to_string_lossy().into_owned();
        let prodigal =
            std::env::var("NGLESS_PRODIGAL_BIN").unwrap_or_else(|_| "prodigal".to_string());
        let mut cmd_args: Vec<String> =
            vec!["-i".to_string(), fp, "-d".to_string(), dnaout.clone()];
        if is_metagenome {
            cmd_args.extend(["-p".to_string(), "meta".to_string()]);
        }
        match &coords_out {
            None => cmd_args.extend(["-o".to_string(), "/dev/null".to_string()]),
            Some(c) => cmd_args.extend([
                "-o".to_string(),
                c.clone(),
                "-f".to_string(),
                "gff".to_string(),
            ]),
        }
        if let Some(ao) = &aa_out {
            cmd_args.extend(["-a".to_string(), ao.clone()]);
        }
        if !include_fragments {
            cmd_args.push("-c".to_string());
        }
        run_subprocess(&prodigal, &cmd_args, "prodigal")?;
        Ok(NGLessObject::Filename(dnaout))
    }

    /// Set up a hash-named action directory (mirrors `setupHashDirectory`): `<basename>/<prefix><8
    /// hash chars>` (plus a `-subsample` suffix under `--subsample`), seeding it with `script.ngl`.
    fn setup_hash_directory(&self, prefix: &str, basename: &str, hash: &str) -> NgResult<String> {
        let short: String = hash.chars().take(8).collect();
        let suffix = if self.subsample { "-subsample" } else { "" };
        let actiondir = format!("{basename}/{prefix}{short}{suffix}");
        std::fs::create_dir_all(&actiondir).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not create directory '{actiondir}': {e}"),
            )
        })?;
        let scriptfile = format!("{actiondir}/script.ngl");
        if !Path::new(&scriptfile).exists() {
            std::fs::write(&scriptfile, &self.script_text).map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not write '{scriptfile}': {e}"),
                )
            })?;
        }
        Ok(actiondir)
    }

    /// Write a mapped read set to `ofile` (mirrors `executeWrite` of an `NGOMappedReadSet`). An
    /// explicit `format={sam|bam}` symbol takes precedence; otherwise the format is inferred from
    /// the filename extension. SAM/BAM conversion goes through samtools.
    fn write_mapped_read_set(
        &self,
        path: &Path,
        ofile: &str,
        format: Option<&str>,
        can_move: bool,
    ) -> NgResult<()> {
        let is_bam = |p: &str| p.ends_with(".bam");
        // Infer the format from the filename (mirrors Haskell's `guessFormat`): `/dev/stdout` and
        // `.sam*` extensions are SAM; `.bam` is BAM; anything else defaults to BAM (with a warning).
        let guess_format = || -> &'static str {
            let sam_ext = [".sam", ".sam.gz", ".sam.bz2", ".sam.zst", ".sam.zstd"];
            if ofile == "/dev/stdout" || sam_ext.iter().any(|e| ofile.ends_with(e)) {
                "sam"
            } else {
                if !is_bam(ofile) {
                    crate::output::warn(
                        self.cur_lno.load(Ordering::Relaxed),
                        &format!(
                            "Cannot determine format of MappedReadSet output based on filename ('{ofile}'). Defaulting to BAM."
                        ),
                    );
                }
                "bam"
            }
        };
        let format = match format {
            Some(f) => f,
            None => guess_format(),
        };
        let src = path.to_string_lossy().to_string();
        // Produce a file in the requested format, converting via samtools when needed.
        let orig: PathBuf = match (format, is_bam(&src)) {
            ("sam", false) => path.to_path_buf(),
            ("sam", true) => {
                let out = self.new_temp_path("converted_", "sam")?;
                crate::samtools::convert_bam_to_sam(path, &out)?;
                out
            }
            ("bam", true) => path.to_path_buf(),
            ("bam", false) => {
                let input = self.samtools_input(path)?;
                let out = self.new_temp_path("converted_", "bam")?;
                crate::samtools::convert_sam_to_bam(&input, &out)?;
                out
            }
            (other, _) => {
                return Err(NgError::script(format!(
                    "write does not accept format {{{other}}} with input type MappedReadSet"
                )))
            }
        };
        move_or_copy_compress(&orig, ofile, can_move, &self.temp_files)
    }

    /// Decode a FASTQ file, register its statistics under `label`, and return a reference to it
    /// (mirrors `asFQFilePathMayQC` with QC enabled). Two bounded passes — encoding detection
    /// (prefix only) then a streaming statistics fold — mirror Haskell's `encodingFor` followed
    /// by `fqStatsC`, so memory stays bounded and the original file is referenced unchanged
    /// (a later `write` reproduces it byte-for-byte). The decode pass still runs to completion,
    /// so the `%4`/length errors fire in the same order (detect, then decode).
    fn load_and_qc(
        &self,
        path: &str,
        label: &str,
        perform_qc: bool,
        forced: Option<FastQEncoding>,
    ) -> NgResult<FastQFilePath> {
        // A forced `encoding=` skips autodetection entirely (mirrors `asFQFilePathMayQC`, where a
        // supplied encoding bypasses `encodingFor`).
        let encoding = match forced {
            Some(e) => e,
            None => fastq::detect_encoding_stream(crate::compression::open_read(path)?)
                .map_err(fastq::in_file(path))?,
        };
        // With `__perform_qc=False` (set by `qcInPreprocess` when the read set is immediately
        // preprocessed), the statistics fold is deferred to the preprocess's `__input_qc` pass; the
        // encoding is still detected so the reference is complete. Mirrors `asFQFilePathMayQC`.
        if perform_qc {
            let mut acc = fastq::FastQStatsAcc::new();
            for r in fastq::fastq_records(crate::compression::open_read(path)?, encoding) {
                acc.update(&r.map_err(fastq::in_file(path))?);
            }
            self.register_fq_stats_from(label, &acc.finish(), encoding);
        }
        Ok(FastQFilePath {
            encoding,
            path: PathBuf::from(path),
        })
    }

    /// Look up the cached number of sequences recorded for `fname` (mirrors `lookupNrSeqs`, which
    /// reads the `fqOutput` accumulator keyed by file name). `fastq`/`paired` register their inputs
    /// under the input path, so a `map` reading those directly finds a count; `None` otherwise.
    fn lookup_nr_seqs(&self, fname: &str) -> Option<i64> {
        self.fq_stats
            .lock()
            .unwrap()
            .iter()
            .find(|f| f.file == fname)
            .map(|f| f.n_seq)
    }

    /// Total number of reads across every file of `rs`, if all of them have a cached count (mirrors
    /// `totalSize` in `interleaveFQs'`). Returns `None` as soon as one file's count is unknown, in
    /// which case the mapping progress bar is suppressed.
    fn readset_total_seqs(&self, rs: &ReadSet) -> Option<u64> {
        let mut total: i64 = 0;
        for (a, b) in &rs.pairs {
            total += self.lookup_nr_seqs(&a.path.to_string_lossy())?;
            total += self.lookup_nr_seqs(&b.path.to_string_lossy())?;
        }
        for s in &rs.singletons {
            total += self.lookup_nr_seqs(&s.path.to_string_lossy())?;
        }
        u64::try_from(total).ok()
    }

    /// Record an already-computed [`fastq::FastQStats`] under `label`, used by the streaming
    /// QC passes (mirrors `outputFQStatistics` given the folded statistics).
    fn register_fq_stats_from(&self, label: &str, st: &fastq::FastQStats, enc: FastQEncoding) {
        self.fq_stats.lock().unwrap().push(FqInfo {
            file: label.to_string(),
            encoding: enc.name().to_string(),
            gc_content: st.gc_fraction(),
            non_atcg: st.non_atcg_fraction(),
            n_seq: st.n_seq,
            n_basepairs: st.num_basepairs(),
            min_len: st.min_len,
            max_len: st.max_len,
            lno: self.cur_lno.load(Ordering::Relaxed),
            qual_percentiles: st.qual_percentiles.clone(),
        });
    }

    /// `qcstats({fastq})`: serialise the collected FASTQ statistics to a TSV temp file and return
    /// it as a counts table (mirrors `executeStats` + `writeOutputTSV` for the fastq case).
    fn execute_qcstats(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let stats_type = match expr {
            NGLessObject::Symbol(s) => s.as_str(),
            other => {
                return Err(NgError::should_not_occur(format!(
                    "qcstats expected a symbol, got {other:?}"
                )))
            }
        };
        match stats_type {
            "fastq" => {
                let tsv = self.format_fq_stats_tsv();
                let path = self.new_temp_path("qcstats.", "tsv")?;
                std::fs::write(&path, tsv).map_err(|e| {
                    NgError::new(
                        NgErrorType::SystemError,
                        format!("Could not write {}: {e}", path.display()),
                    )
                })?;
                Ok(NGLessObject::Counts(path))
            }
            "mapping" => {
                let tsv = self.format_map_stats_tsv();
                let path = self.new_temp_path("qcstats.", "tsv")?;
                std::fs::write(&path, tsv).map_err(|e| {
                    NgError::new(
                        NgErrorType::SystemError,
                        format!("Could not write {}: {e}", path.display()),
                    )
                })?;
                Ok(NGLessObject::Counts(path))
            }
            other => Err(NgError::script(format!("Unknown stats type: {other}"))),
        }
    }

    /// Serialise collected FASTQ stats as the transposed TSV produced by `writeOutputTSV`.
    fn format_fq_stats_tsv(&self) -> String {
        let stats = self.fq_stats.lock().unwrap();
        let mut out = String::from("\tstats\n");
        for (i, info) in stats.iter().enumerate() {
            // Keys in the alphabetical order produced by Haskell's `sort` over (key, value).
            let rows = [
                ("encoding", info.encoding.clone()),
                ("file", info.file.clone()),
                ("gcContent", show_double(info.gc_content)),
                ("maxSeqLen", info.max_len.to_string()),
                ("minSeqLen", info.min_len.to_string()),
                ("nonATCGFraction", show_double(info.non_atcg)),
                ("numBasepairs", info.n_basepairs.to_string()),
                ("numSeqs", info.n_seq.to_string()),
            ];
            for (k, v) in rows {
                out.push_str(&format!("{i}:{k}\t{v}\n"));
            }
        }
        out
    }

    /// Serialise collected mapping stats as the transposed TSV produced by `writeOutputTSV` for the
    /// mapping case (`encodeMapStats`: keys sorted alphabetically). Empty input yields an empty file.
    fn format_map_stats_tsv(&self) -> String {
        let stats = self.map_stats.lock().unwrap();
        if stats.is_empty() {
            return String::new();
        }
        let mut out = String::from("\tstats\n");
        for (i, info) in stats.iter().enumerate() {
            // Keys in the alphabetical order produced by Haskell's `sort` over (key, value).
            let rows = [
                ("aligned", info.aligned.to_string()),
                ("inputFile", info.input_file.clone()),
                ("lineNumber", info.lno.to_string()),
                ("reference", info.reference.clone()),
                ("total", info.total.to_string()),
                ("unique", info.unique.to_string()),
            ];
            for (k, v) in rows {
                out.push_str(&format!("{i}:{k}\t{v}\n"));
            }
        }
        out
    }

    /// Reserve a fresh temp file under the configured temp directory, creating it
    /// exclusively (`O_EXCL`) and registering it for cleanup at the end of the run. See
    /// [`crate::tempfiles::TempFiles::new_file`].
    fn new_temp_path(&self, prefix: &str, ext: &str) -> NgResult<PathBuf> {
        self.temp_files.new_file(prefix, ext)
    }

    // --- fastq / preprocess --------------------------------------------------

    /// `fastq(fname)`: reference the input file with its detected (or given) encoding. The file
    /// is *not* rewritten, so a later `write` reproduces it byte-for-byte (mirrors
    /// `executeFastq` for the non-interleaved case).
    fn execute_fastq(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let name = as_string(expr, "fastq")?;
        // `fastq(fname, interleaved=True)` splits an interleaved file into a paired read set.
        if lookup_bool(args, "interleaved", false)? {
            let readset = self.uninterleave(&self.spool_if_stream(&name)?)?;
            return Ok(NGLessObject::ReadSet { name, readset });
        }
        let perform_qc = lookup_bool(args, "__perform_qc", true)?;
        let forced = lookup_encoding(args)?;
        let (path, label) = self.fastq_input(&name)?;
        let fqf = self.load_and_qc(&path, &label, perform_qc, forced)?;
        Ok(NGLessObject::ReadSet {
            name,
            readset: ReadSet {
                pairs: Vec::new(),
                singletons: vec![fqf],
            },
        })
    }

    /// Split an interleaved FASTQ file into pair.1/pair.2/singles temp files (mirrors
    /// `uninterleave`). Consecutive records whose headers are compatible (`compatible_header`)
    /// become a mate pair; any record that does not pair with its successor is a singleton. The
    /// result is always one pair entry and one singletons entry, even when a file is empty.
    fn uninterleave(&self, path: &str) -> NgResult<ReadSet> {
        let enc = fastq::detect_encoding_stream(crate::compression::open_read(path)?)
            .map_err(fastq::in_file(path))?;
        let (f1, f2, f3) = (
            self.new_temp_path("uninterleave_", "fq")?,
            self.new_temp_path("uninterleave_", "fq")?,
            self.new_temp_path("uninterleave_", "fq")?,
        );
        let mut w1 = crate::compression::StreamWriter::create(&f1.to_string_lossy())?;
        let mut w2 = crate::compression::StreamWriter::create(&f2.to_string_lossy())?;
        let mut ws = crate::compression::StreamWriter::create(&f3.to_string_lossy())?;
        // Statistics are computed over the whole input file (the `passthroughSink fqStatsC`).
        let mut acc = fastq::FastQStatsAcc::new();
        let mut it = fastq::fastq_records(crate::compression::open_read(path)?, enc);
        // One-record lookahead (not `Peekable`, so iterator errors propagate cleanly): a record
        // is paired with its successor when their headers are compatible, else it is a singleton
        // and the successor is re-examined as the next current record.
        let mut held: Option<ShortRead> = None;
        loop {
            let cur = match held.take() {
                Some(r) => r,
                None => match it.next() {
                    Some(r) => r?,
                    None => break,
                },
            };
            acc.update(&cur);
            match it.next() {
                Some(nxt) => {
                    let nxt = nxt?;
                    if fastq::compatible_header(&cur.header, &nxt.header) {
                        acc.update(&nxt);
                        w1.write_chunk(fastq::fq_encode(enc, &cur).as_bytes())?;
                        w2.write_chunk(fastq::fq_encode(enc, &nxt).as_bytes())?;
                    } else {
                        ws.write_chunk(fastq::fq_encode(enc, &cur).as_bytes())?;
                        held = Some(nxt);
                    }
                }
                None => {
                    ws.write_chunk(fastq::fq_encode(enc, &cur).as_bytes())?;
                    break;
                }
            }
        }
        w1.finish()?;
        w2.finish()?;
        ws.finish()?;
        self.register_fq_stats_from(path, &acc.finish(), enc);
        Ok(ReadSet {
            pairs: vec![(
                FastQFilePath {
                    encoding: enc,
                    path: f1,
                },
                FastQFilePath {
                    encoding: enc,
                    path: f2,
                },
            )],
            singletons: vec![FastQFilePath {
                encoding: enc,
                path: f3,
            }],
        })
    }

    /// The file to read a FASTQ input `name` from, and the name to report its statistics under:
    /// a stream is first copied to a temporary file ([`spool_if_stream`](Self::spool_if_stream)),
    /// then subsampled if `--subsample` is active.
    fn fastq_input(&self, name: &str) -> NgResult<(String, String)> {
        let src = self.spool_if_stream(name)?;
        let path = self.maybe_subsample(&src)?;
        let label = if src != name {
            name.to_string()
        } else {
            path.clone()
        };
        Ok((path, label))
    }

    /// A FASTQ input is read several times (to detect the encoding, for the QC statistics, and
    /// whenever the reads are used), so one that can only be read once (standard input, a pipe,
    /// or a process substitution such as `<(zcat a.fq.gz)`) is first copied to a temporary file,
    /// whose name keeps the compression extension of `path`. Anything else is returned unchanged
    /// (including a missing file, which is reported when it is opened).
    fn spool_if_stream(&self, path: &str) -> NgResult<String> {
        use crate::compression::{detect, Compress};
        match std::fs::metadata(path) {
            Ok(m) if !m.is_file() && !m.is_dir() => {}
            _ => return Ok(path.to_string()),
        }
        let ext = match detect(path) {
            Compress::None => "fq",
            Compress::Gzip => "fq.gz",
            Compress::Bzip2 => "fq.bz2",
            Compress::Xz => "fq.xz",
            Compress::Zstd => "fq.zst",
        };
        let out = self.new_temp_path("stream_input.", ext)?;
        let err = |e: std::io::Error| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not copy {path} to {}: {e}", out.display()),
            )
        };
        let mut input = std::fs::File::open(path).map_err(err)?;
        let mut output = std::fs::File::create(&out).map_err(err)?;
        std::io::copy(&mut input, &mut output).map_err(err)?;
        Ok(out.to_string_lossy().into_owned())
    }

    /// If `--subsample` is active, deterministically keep a 1/10 sample of the FASTQ records and
    /// return the path to a temp file holding them; otherwise return `path` unchanged (mirrors
    /// `optionalSubsample`/`performSubsample`).
    fn maybe_subsample(&self, path: &str) -> NgResult<String> {
        if !self.subsample {
            return Ok(path.to_string());
        }
        let input = crate::compression::open_read(path)?;
        let out = self.new_temp_path("subsampled.", "fq")?;
        std::fs::File::create(&out)
            .and_then(|f| subsample_stream(input, std::io::BufWriter::new(f)))
            .map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not subsample {path} into {}: {e}", out.display()),
                )
            })?;
        Ok(out.to_string_lossy().into_owned())
    }

    /// `paired(mate1, second=mate2, singles=mate3)`: reference the mate files (mirrors
    /// `executePaired`). The mates must share an encoding; an empty `singles` file (or one whose
    /// encoding disagrees but is empty) is dropped.
    fn execute_paired(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let mate1 = as_string(expr, "paired")?;
        let mate2 = match lookup_arg(args, "second") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => return Err(NgError::script("paired: a second mate file is required")),
        };
        let mate3 = match lookup_arg(args, "singles") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => String::new(),
        };
        let perform_qc = lookup_bool(args, "__perform_qc", true)?;
        let forced = lookup_encoding(args)?;
        let (p1, label1) = self.fastq_input(&mate1)?;
        let (p2, label2) = self.fastq_input(&mate2)?;
        let f1 = self.load_and_qc(&p1, &label1, perform_qc, forced)?;
        let f2 = self.load_and_qc(&p2, &label2, perform_qc, forced)?;
        if f1.encoding != f2.encoding {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!(
                    "Mates do not seem to have the same quality encoding! ([{mate1}] vs [{mate2}])."
                ),
            ));
        }
        let pair = (f1.clone(), f2);
        let singletons = if mate3.is_empty() {
            Vec::new()
        } else {
            let (p3, label3) = self.fastq_input(&mate3)?;
            // QC stats are registered for the singles file even if it is later dropped (unless QC
            // is deferred to the preprocess via `__perform_qc=False`). The `n_singles3` count drives
            // the empty-file drop below, so it is always computed.
            let enc3 = match forced {
                Some(e) => e,
                None => fastq::detect_encoding_stream(crate::compression::open_read(&p3)?)
                    .map_err(fastq::in_file(&p3))?,
            };
            let mut acc3 = fastq::FastQStatsAcc::new();
            for r in fastq::fastq_records(crate::compression::open_read(&p3)?, enc3) {
                acc3.update(&r?);
            }
            let n_singles3 = acc3.n_seq();
            if perform_qc {
                self.register_fq_stats_from(&label3, &acc3.finish(), enc3);
            }
            if f1.encoding != enc3 {
                // Special case seen in the wild: an empty singles file with a default encoding.
                if n_singles3 == 0 {
                    Vec::new()
                } else {
                    return Err(NgError::new(NgErrorType::DataError,
                        format!("Mates do not seem to have the same quality encoding! (paired mates vs single [{mate3}]).")));
                }
            } else {
                vec![FastQFilePath {
                    encoding: enc3,
                    path: PathBuf::from(&p3),
                }]
            }
        };
        Ok(NGLessObject::ReadSet {
            name: mate1,
            readset: ReadSet {
                pairs: vec![pair],
                singletons,
            },
        })
    }

    /// `group([rs...], name=...)`: combine read sets into one named read set (mirrors
    /// `executeGroup`/`groupFiles`). A single member is just renamed; multiple members have their
    /// pair- and singleton-file lists concatenated in order.
    fn execute_group(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let name = match lookup_arg(args, "name") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => {
                return Err(NgError::script(
                    "group: argument `name` (a string) is required",
                ))
            }
        };
        let members = match expr {
            NGLessObject::List(items) => items,
            other => {
                return Err(NgError::should_not_occur(format!(
                    "group expected a list of read sets, got {other:?}"
                )))
            }
        };
        let mut pairs = Vec::new();
        let mut singletons = Vec::new();
        for m in members {
            match m {
                NGLessObject::ReadSet { readset, .. } => {
                    pairs.extend(readset.pairs.iter().cloned());
                    singletons.extend(readset.singletons.iter().cloned());
                }
                other => {
                    return Err(NgError::should_not_occur(format!(
                        "In group call, all arguments should have been read sets, got {other:?}"
                    )))
                }
            }
        }
        if pairs.is_empty() && singletons.is_empty() {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!("Attempted to group sample '{name}' but sample is empty (no read files)."),
            ));
        }
        Ok(NGLessObject::ReadSet {
            name,
            readset: ReadSet { pairs, singletons },
        })
    }

    /// `load_fastq_directory(dir)` / `load_mocat_sample(dir)`: discover FASTQ files in a directory,
    /// pairing them by suffix, and group them into a single named read set (mirrors
    /// `executeLoad`/`loadDirectoryFiles` in BuiltinModules/LoadDirectory.hs).
    fn execute_load_directory(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let basedir = as_string(expr, "load_fastq_directory")?;
        if !Path::new(&basedir).is_dir() {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!("Attempting to load directory '{basedir}', but directory does not exist."),
            ));
        }
        // Glob `<dir>/*.{fq,fastq}{,.gz,.bz2,.xz}` and sort (mirrors the `exts`/`namesMatching` set).
        let mut fqfiles: Vec<String> = Vec::new();
        for entry in std::fs::read_dir(&basedir).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not read directory {basedir}: {e}"),
            )
        })? {
            let entry = entry.map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Error reading directory: {e}"),
                )
            })?;
            let fname = entry.file_name().to_string_lossy().into_owned();
            if fastq_directory_exts()
                .iter()
                .any(|ext| fname.ends_with(ext))
            {
                fqfiles.push(
                    Path::new(&basedir)
                        .join(&fname)
                        .to_string_lossy()
                        .into_owned(),
                );
            }
        }
        fqfiles.sort();

        // Forward the hidden `__perform_qc` (set by `qcInPreprocess`) and the `encoding` passthrough
        // to the per-file `fastq`/`paired` loads, so QC deferral and a forced encoding both
        // propagate through directory/mocat loading (mirrors `loadDirectoryFiles`).
        let perform_qc = lookup_bool(args, "__perform_qc", true)?;
        let encoding = lookup_symbol(args, "encoding", "auto")?;
        let passthru = || {
            vec![
                ("__perform_qc".to_string(), NGLessObject::Bool(perform_qc)),
                (
                    "encoding".to_string(),
                    NGLessObject::Symbol(encoding.clone()),
                ),
            ]
        };
        let (singletons, paired) = match_up(&fqfiles)?;
        let mut members: Vec<NGLessObject> = Vec::new();
        for f in &singletons {
            members.push(self.execute_fastq(&NGLessObject::String(f.clone()), &passthru())?);
        }
        for p in &paired {
            let mut pargs = vec![("second".to_string(), NGLessObject::String(p.1.clone()))];
            pargs.extend(passthru());
            if let Some(singles) = &p.2 {
                pargs.push(("singles".to_string(), NGLessObject::String(singles.clone())));
            }
            members.push(self.execute_paired(&NGLessObject::String(p.0.clone()), &pargs)?);
        }
        self.execute_group(
            &NGLessObject::List(members),
            &[("name".to_string(), NGLessObject::String(basedir))],
        )
    }

    /// `load_sample_list(yaml)`: parse a YAML sample manifest into a list of named read sets
    /// (mirrors `executeLoadSampleList`/`normalize` in BuiltinModules/Samples.hs). All files are
    /// referenced with Sanger encoding, as in the Haskell code.
    fn execute_load_sample_list(&self, expr: &NGLessObject) -> NgResult<NGLessObject> {
        let fname = as_string(expr, "load_sample_list")?;
        let text = std::fs::read_to_string(&fname).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not read sample information file {fname}: {e}"),
            )
        })?;
        let parsed: SampleFile = serde_yaml::from_str(&text).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not parse sample information file {fname}. Error was `{e}`"),
            )
        })?;
        let mut out = Vec::new();
        for (name, entries) in parsed.samples {
            let mut pairs = Vec::new();
            let mut singletons = Vec::new();
            let resolve = |p: &str| -> FastQFilePath {
                let path = match &parsed.basedir {
                    Some(base) if !Path::new(p).is_absolute() => {
                        Path::new(base).join(p).to_string_lossy().into_owned()
                    }
                    _ => p.to_string(),
                };
                FastQFilePath {
                    encoding: FastQEncoding::Sanger,
                    path: PathBuf::from(path),
                }
            };
            let invalid =
                || NgError::new(NgErrorType::DataError, format!("Invalid sample '{name}'"));
            for entry in entries {
                if let Some(v) = entry.get("paired") {
                    let seq = v.as_sequence().ok_or_else(invalid)?;
                    let files: Vec<&str> = seq.iter().filter_map(|e| e.as_str()).collect();
                    if files.len() != 2 {
                        return Err(NgError::new(
                            NgErrorType::DataError,
                            format!("Invalid paired sample '{name}'"),
                        ));
                    }
                    pairs.push((resolve(files[0]), resolve(files[1])));
                } else if let Some(v) = entry.get("single") {
                    // A bare string or a one-element list (mirrors the aeson parser).
                    if let Some(s) = v.as_str() {
                        singletons.push(resolve(s));
                    } else if let Some(seq) = v.as_sequence() {
                        let files: Vec<&str> = seq.iter().filter_map(|e| e.as_str()).collect();
                        if files.len() != 1 {
                            return Err(invalid());
                        }
                        singletons.push(resolve(files[0]));
                    } else {
                        return Err(invalid());
                    }
                } else {
                    return Err(invalid());
                }
            }
            out.push(NGLessObject::ReadSet {
                name,
                readset: ReadSet { pairs, singletons },
            });
        }
        Ok(NGLessObject::List(out))
    }

    /// `load_sample_from_yaml(yaml, sample=...)`: parse the YAML sample manifest and return the
    /// single named read set (mirrors `executeLoadSample` in BuiltinModules/Samples.hs).
    fn execute_load_sample(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        let sample = match lookup_arg(args, "sample") {
            Some(NGLessObject::String(s)) => s.clone(),
            _ => {
                return Err(NgError::script(
                    "load_sample_from_yaml arguments: could not find string argument `sample`"
                        .to_string(),
                ))
            }
        };
        let fname = as_string(expr, "load_sample_from_yaml")?;
        let samples = self.execute_load_sample_list(expr)?;
        let NGLessObject::List(l) = samples else {
            return Err(NgError::should_not_occur(
                "load_sample_from_yaml: sample list is not a list",
            ));
        };
        for s in l {
            if let NGLessObject::ReadSet { name, .. } = &s {
                if *name == sample {
                    return Ok(s);
                }
            }
        }
        Err(NgError::new(
            NgErrorType::DataError,
            format!("load_sample_from_yaml: sample \"{sample}\" not found in file \"{fname}\""),
        ))
    }

    /// `preprocess(rs) using |read|: ...`: stream the read set through the block (mirrors
    /// `executePreprocess`). Paired reads are processed in lockstep — a pair where both mates
    /// survive stays paired, a pair where one survives becomes a singleton (`keep_singles`,
    /// default true). Output encoding is the common input encoding, or Sanger if they disagree.
    #[allow(clippy::too_many_lines)]
    fn execute_preprocess(
        &self,
        readset: &NGLessObject,
        block: &Block,
        input_qc: bool,
        keep_singles: bool,
        final_ofile: Option<&str>,
    ) -> NgResult<NGLessObject> {
        let (name, rs) = match readset {
            NGLessObject::ReadSet { name, readset } => (name.clone(), readset.clone()),
            other => {
                return Err(NgError::should_not_occur(format!(
                    "preprocess expected a read set, got {other:?}"
                )))
            }
        };
        let mut inputs: Vec<FastQFilePath> = Vec::new();
        for (a, b) in &rs.pairs {
            inputs.push(a.clone());
            inputs.push(b.clone());
        }
        inputs.extend(rs.singletons.iter().cloned());
        // `__input_qc`: the per-input-file QC statistics that `qcInPreprocess` deferred from load
        // time are folded in the same streaming pass as the preprocessing itself (one accumulator
        // per input file, below), rather than in a separate decompress-and-parse pass over every
        // input. They are registered (in mate.1, mate.2, singles order) *before* the output-slot
        // stats, matching the order the loader would have produced.
        let outenc = output_encoding(&inputs);
        let var = &block.variable.0;

        // Stream through three output writers (pair.1, pair.2, singles), collecting QC stats per
        // output in one pass (mirrors executePreprocess: open all three, stream, then delete the
        // empty ones and pick the result shape from the per-output counts). Temp paths are
        // allocated up front in slot order; the `.fq.zst` extension makes `StreamWriter` compress
        // them with zstd on a background thread (mirroring Haskell's `preprocessed.*.fq.zst`). The
        // downstream mapper input (`write_interleaved`) decompresses transparently via `open_read`.
        // When the result is only going to be moved to `final_ofile` (`__final_output_name`), the
        // temporaries use that file's compression instead, so the write is a rename rather than a
        // recompression (the write itself checks the formats match, so this is only a hint).
        let ext = preprocess_temp_ext(final_ofile, self.subsample);
        let p1path = self.new_temp_path("preprocessed.1.", ext)?;
        let p2path = self.new_temp_path("preprocessed.2.", ext)?;
        let spath = self.new_temp_path("preprocessed.singles.", ext)?;
        let mut w1 =
            crate::compression::StreamWriter::create_intermediate(&p1path.to_string_lossy())?;
        let mut w2 =
            crate::compression::StreamWriter::create_intermediate(&p2path.to_string_lossy())?;
        let mut ws =
            crate::compression::StreamWriter::create_intermediate(&spath.to_string_lossy())?;
        let (mut a1, mut a2, mut as_) = (
            fastq::FastQStatsAcc::new(),
            fastq::FastQStatsAcc::new(),
            fastq::FastQStatsAcc::new(),
        );

        // The per-read work — decoding the FASTQ records, running the user block, re-encoding the
        // survivors and accumulating QC statistics — is run in parallel over blocks of `BLOCK`
        // records via `par_for_each_ordered`, which hands the results back in input order. This
        // thread only cuts the (already decompressed, see `open_read`) input into raw blocks of
        // lines, which is cheap, so it keeps the workers fed. Each worker encodes its block into
        // local byte buffers and local QC accumulators; the sink then writes those bytes (in order)
        // and merges the accumulators — so the output is byte-identical at any `--jobs` count.
        // With `--jobs 1` this degrades to a serial loop.
        let n_threads = crate::parallel::n_threads();
        const BLOCK: usize = 4096;

        // Pairs: stream both mates in lockstep, block by block, each to its end. The mates must
        // have the same number of records: if one file ends before the other, that is a data error
        // (silently stopping at the shorter mate would drop the longer mate's extra reads).
        // Input accumulators, one per input file, in `inputs` order (mate.1, mate.2 per pair,
        // then singles).
        let mut input_accs: Vec<fastq::FastQStatsAcc> = Vec::new();
        for (f1, f2) in &rs.pairs {
            let names = fastq::MateNameCheck::new(&f1.path, &f2.path);
            let mismatch = |longer: &FastQFilePath, shorter: &FastQFilePath| {
                NgError::new(
                    NgErrorType::DataError,
                    format!(
                        "Paired-end FastQ files have a different number of reads: \
                         '{}' has more reads than its mate '{}' (the files may be \
                         truncated or not actually paired)",
                        longer.path.display(),
                        shorter.path.display()
                    ),
                )
            };
            let process_pairs = |chunk: NgResult<(
                fastq::RawFastqChunk,
                FastQEncoding,
                fastq::RawFastqChunk,
                FastQEncoding,
            )>|
             -> NgResult<PairBlockOut> {
                let (c1, enc1, c2, enc2) = chunk?;
                let mut out = PairBlockOut::default();
                let mut recs1 = c1.records(enc1);
                let mut recs2 = c2.records(enc2);
                loop {
                    let r1 = recs1.next().transpose().map_err(fastq::in_file(&f1.path))?;
                    let r2 = recs2.next().transpose().map_err(fastq::in_file(&f2.path))?;
                    let (r1, r2) = match (r1, r2) {
                        (Some(r1), Some(r2)) => (r1, r2),
                        (None, None) => break,
                        (Some(_), None) => return Err(mismatch(f1, f2)),
                        (None, Some(_)) => return Err(mismatch(f2, f1)),
                    };
                    names.check(&r1.header, &r2.header);
                    if input_qc {
                        out.i1.update(&r1);
                        out.i2.update(&r2);
                    }
                    let o1 = self.run_block_on_read(var, r1, block)?;
                    let o2 = self.run_block_on_read(var, r2, block)?;
                    match (o1, o2) {
                        (Some(a), Some(b)) => {
                            fastq::fq_encode_into(outenc, &a, &mut out.w1);
                            out.a1.update(&a);
                            fastq::fq_encode_into(outenc, &b, &mut out.w2);
                            out.a2.update(&b);
                        }
                        (Some(r), None) | (None, Some(r)) => {
                            if keep_singles {
                                fastq::fq_encode_into(outenc, &r, &mut out.ws);
                                out.as_.update(&r);
                            }
                        }
                        (None, None) => {}
                    }
                }
                Ok(out)
            };
            let (enc1, enc2) = (f1.encoding, f2.encoding);
            let mut chunks1 = fastq::raw_fastq_chunks(
                crate::compression::open_read(&f1.path.to_string_lossy())?,
                BLOCK,
            );
            let mut chunks2 = fastq::raw_fastq_chunks(
                crate::compression::open_read(&f2.path.to_string_lossy())?,
                BLOCK,
            );
            let mut done = false;
            let (in_f1, in_f2) = (fastq::in_file(&f1.path), fastq::in_file(&f2.path));
            // Every block but the last of a file is exactly `4 * BLOCK` lines, so blocks stay
            // aligned record-for-record. An exhausted mate yields empty blocks, so a worker sees
            // the asymmetric end of the files (and reports it) in the first block where they differ.
            let pair_chunks = std::iter::from_fn(move || {
                if done {
                    return None;
                }
                let c1 = match chunks1.next() {
                    Some(Ok(c)) => c,
                    Some(Err(e)) => {
                        done = true;
                        return Some(Err(in_f1(e)));
                    }
                    None => Default::default(),
                };
                let c2 = match chunks2.next() {
                    Some(Ok(c)) => c,
                    Some(Err(e)) => {
                        done = true;
                        return Some(Err(in_f2(e)));
                    }
                    None => Default::default(),
                };
                if c1.n_lines() == 0 && c2.n_lines() == 0 {
                    return None;
                }
                if c1.n_lines() != c2.n_lines() {
                    // One file has ended (or is truncated): this block is the last one.
                    done = true;
                }
                Some(Ok((c1, enc1, c2, enc2)))
            });
            let (mut i1, mut i2) = (fastq::FastQStatsAcc::new(), fastq::FastQStatsAcc::new());
            crate::parallel::par_for_each_ordered(
                pair_chunks,
                n_threads,
                process_pairs,
                |out: NgResult<PairBlockOut>| -> NgResult<()> {
                    let out = out?;
                    w1.write_chunk(&out.w1)?;
                    w2.write_chunk(&out.w2)?;
                    ws.write_chunk(&out.ws)?;
                    a1.merge(&out.a1);
                    a2.merge(&out.a2);
                    as_.merge(&out.as_);
                    i1.merge(&out.i1);
                    i2.merge(&out.i2);
                    Ok(())
                },
            )?;
            input_accs.push(i1);
            input_accs.push(i2);
        }

        // Singletons: appended to the singles output after the pair-derived singles, in order.
        let process_singles =
            |chunk: NgResult<(fastq::RawFastqChunk, FastQEncoding)>| -> NgResult<SingleBlockOut> {
                let (chunk, enc) = chunk?;
                let mut out = SingleBlockOut::default();
                for r in chunk.records(enc) {
                    let r = r?;
                    if input_qc {
                        out.is.update(&r);
                    }
                    if let Some(sr) = self.run_block_on_read(var, r, block)? {
                        fastq::fq_encode_into(outenc, &sr, &mut out.ws);
                        out.as_.update(&sr);
                    }
                }
                Ok(out)
            };
        for fqf in &rs.singletons {
            let enc = fqf.encoding;
            let single_chunks = fastq::raw_fastq_chunks(
                crate::compression::open_read(&fqf.path.to_string_lossy())?,
                BLOCK,
            )
            .map(move |c| c.map(|c| (c, enc)));
            let mut is = fastq::FastQStatsAcc::new();
            crate::parallel::par_for_each_ordered(
                single_chunks,
                n_threads,
                process_singles,
                |out: NgResult<SingleBlockOut>| -> NgResult<()> {
                    let out = out?;
                    ws.write_chunk(&out.ws)?;
                    as_.merge(&out.as_);
                    is.merge(&out.is);
                    Ok(())
                },
            )
            .map_err(fastq::in_file(&fqf.path))?;
            input_accs.push(is);
        }
        w1.finish()?;
        w2.finish()?;
        ws.finish()?;

        // Register QC statistics for all three output slots, as executePreprocess does (before
        // deciding the result shape), labelled with the preprocess statement's line number.
        if input_qc {
            for (fqf, acc) in inputs.iter().zip(&input_accs) {
                self.register_fq_stats_from(
                    &fqf.path.to_string_lossy(),
                    &acc.finish(),
                    fqf.encoding,
                );
            }
        }
        let lno = self.cur_lno.load(Ordering::Relaxed);
        self.register_fq_stats_from(&format!("preproc.lno{lno}.pairs.1"), &a1.finish(), outenc);
        self.register_fq_stats_from(&format!("preproc.lno{lno}.pairs.2"), &a2.finish(), outenc);
        self.register_fq_stats_from(&format!("preproc.lno{lno}.singles"), &as_.finish(), outenc);

        // Choose the result shape exactly as executePreprocess does, then delete the temp files
        // the result does not reference (instead of never writing them — unobservable, and what
        // Haskell does).
        let (n_pairs, n_singles) = (a1.n_seq() > 0, as_.n_seq() > 0);
        let f1 = FastQFilePath {
            encoding: outenc,
            path: p1path.clone(),
        };
        let f2 = FastQFilePath {
            encoding: outenc,
            path: p2path.clone(),
        };
        let fs = FastQFilePath {
            encoding: outenc,
            path: spath.clone(),
        };
        // `keep` flags are [pair.1, pair.2, singles].
        let (readset, keep) = match (n_pairs, n_singles) {
            (true, false) => (
                ReadSet {
                    pairs: vec![(f1, f2)],
                    singletons: Vec::new(),
                },
                [true, true, false],
            ),
            (false, true) => (
                ReadSet {
                    pairs: Vec::new(),
                    singletons: vec![fs],
                },
                [false, false, true],
            ),
            _ if rs.pairs.is_empty() => (
                ReadSet {
                    pairs: Vec::new(),
                    singletons: vec![fs],
                },
                [false, false, true],
            ),
            _ => (
                ReadSet {
                    pairs: vec![(f1, f2)],
                    singletons: vec![fs],
                },
                [true, true, true],
            ),
        };
        for (kept, path) in [(keep[0], &p1path), (keep[1], &p2path), (keep[2], &spath)] {
            if !kept {
                let _ = std::fs::remove_file(path);
            }
        }
        Ok(NGLessObject::ReadSet { name, readset })
    }

    /// `unique(reads, max_copies=N)`: drop duplicate reads, keeping at most `max_copies`
    /// copies of each distinct sequence (mirrors `Interpretation/Unique.executeUnique`). Only
    /// single-end read sets are supported (as in Haskell); a list of read sets is mapped
    /// element-wise. Each input file is streamed to a fresh gzipped temp file.
    fn execute_unique(
        &self,
        expr: &NGLessObject,
        args: &[(String, NGLessObject)],
    ) -> NgResult<NGLessObject> {
        if let NGLessObject::List(items) = expr {
            let mut out = Vec::with_capacity(items.len());
            for item in items {
                out.push(self.execute_unique(item, args)?);
            }
            return Ok(NGLessObject::List(out));
        }
        let max_copies = lookup_int(args, "max_copies", 1)?;
        if max_copies < 1 {
            return Err(NgError::script(format!(
                "unique: max_copies must be at least 1, got {max_copies}"
            )));
        }
        let (name, rs) = match expr {
            NGLessObject::ReadSet { name, readset } => (name.clone(), readset.clone()),
            other => {
                return Err(NgError::should_not_occur(format!(
                    "executeUnique: Cannot handle argument {other:?}"
                )))
            }
        };
        if !rs.pairs.is_empty() || rs.singletons.len() != 1 {
            return Err(NgError::should_not_occur(
                "executeUnique: Cannot handle paired-end read set",
            ));
        }
        let input = &rs.singletons[0];
        let dest = self.new_temp_path("unique.", "fq.gz")?;
        let reader = crate::compression::open_read(&input.path.to_string_lossy())?;
        let mut writer = crate::compression::StreamWriter::create(&dest.to_string_lossy())?;
        fastq::unique_reads(reader, &mut writer, input.encoding, max_copies as usize)?;
        writer.finish()?;
        Ok(NGLessObject::ReadSet {
            name,
            readset: ReadSet {
                pairs: Vec::new(),
                singletons: vec![FastQFilePath {
                    encoding: input.encoding,
                    path: dest,
                }],
            },
        })
    }

    /// Run the preprocess block on a single read, returning `None` if it was discarded.
    fn run_block_on_read(
        &self,
        var: &str,
        r: ShortRead,
        block: &Block,
    ) -> NgResult<Option<ShortRead>> {
        let (status, value) = self.interpret_block_stmt(var, NGLessObject::Read(r), &block.body)?;
        match status {
            BlockStatus::Discarded => Ok(None),
            BlockStatus::Ok | BlockStatus::Continued => match value {
                NGLessObject::Read(sr) => Ok(Some(sr)),
                other => Err(NgError::should_not_occur(format!(
                    "preprocess block produced a non-read value: {other:?}"
                ))),
            },
        }
    }

    /// Interpret one block statement, mirroring `interpretBlock1`/`interpretBlock`. The block
    /// variable `name` currently holds `value`; returns the updated value and the status.
    fn interpret_block_stmt(
        &self,
        name: &str,
        value: NGLessObject,
        e: &Expression,
    ) -> NgResult<(BlockStatus, NGLessObject)> {
        match e {
            Expression::Assignment(Variable(n), val) => {
                let v = self.eval_block_expr(val, name, &value)?;
                if n != name {
                    return Err(NgError::should_not_occur(format!(
                        "only assignments to the block variable are possible [assigning to '{n}']"
                    )));
                }
                Ok((BlockStatus::Ok, v))
            }
            Expression::Discard => Ok((BlockStatus::Discarded, value)),
            Expression::Continue => Ok((BlockStatus::Continued, value)),
            // The `if len(read) <op> N: discard` fast path produced by `if_len_discard_special`
            // (mirrors the `Optimized (LenThresholdDiscard ...)` case in `interpretBlock1`): test
            // the read length directly instead of building intermediate values per read.
            Expression::Optimized(OptimizedExpression::LenThresholdDiscard(
                Variable(v),
                op,
                thresh,
            )) => {
                let r = match &value {
                    NGLessObject::Read(r) if v == name => r,
                    _ => {
                        return Err(NgError::should_not_occur(format!(
                            "Variable name not found in optimized processing {v}"
                        )))
                    }
                };
                let len = r.len() as i64;
                let discard = match op {
                    BOp::LT => len < *thresh,
                    BOp::GT => len > *thresh,
                    BOp::LTE => len <= *thresh,
                    BOp::GTE => len >= *thresh,
                    // The transform only produces the four ordering operators above.
                    _ => unreachable!("unexpected operator in LenThresholdDiscard"),
                };
                let status = if discard {
                    BlockStatus::Discarded
                } else {
                    BlockStatus::Ok
                };
                Ok((status, value))
            }
            // The `read = substrim(read, min_quality=N)` fast path produced by `substrim_reassign`
            // (mirrors the `Optimized (SubstrimReassign ...)` case in `interpretBlock1`): apply
            // `substrim` in place on the block variable's read.
            Expression::Optimized(OptimizedExpression::SubstrimReassign(Variable(v), mq)) => {
                let r = match &value {
                    NGLessObject::Read(r) if v == name => r,
                    _ => {
                        return Err(NgError::should_not_occur(format!(
                            "Variable name not found in optimized processing {v}"
                        )))
                    }
                };
                Ok((
                    BlockStatus::Ok,
                    NGLessObject::Read(fastq::substrim(*mq as i32, r)),
                ))
            }
            Expression::Condition(c, t_branch, f_branch) => {
                let cond = match self.eval_block_expr(c, name, &value)? {
                    NGLessObject::Bool(b) => b,
                    _ => {
                        return Err(NgError::should_not_occur(
                            "Wrong type for condition (interpret_block_stmt)",
                        ))
                    }
                };
                self.interpret_block_stmt(name, value, if cond { t_branch } else { f_branch })
            }
            Expression::Sequence(es) => {
                let mut value = value;
                for e in es {
                    let (status, v) = self.interpret_block_stmt(name, value, e)?;
                    value = v;
                    if status != BlockStatus::Ok {
                        return Ok((status, value));
                    }
                }
                Ok((BlockStatus::Ok, value))
            }
            other => Err(NgError::should_not_occur(format!(
                "interpret_block_stmt: unexpected {other:?}"
            ))),
        }
    }

    /// Evaluate an expression inside a block, mirroring `interpretPreProcessExpr`: the trimming
    /// functions operate on the (read) value, everything else is ordinary evaluation with the
    /// block variable overlaid.
    fn eval_block_expr(
        &self,
        e: &Expression,
        name: &str,
        value: &NGLessObject,
    ) -> NgResult<NGLessObject> {
        let overlay = Some((name, value));
        if let Expression::FunctionCall(FuncName(fname), var, args, _) = e {
            match fname.as_str() {
                "substrim" => {
                    let r = self.eval_read(var, overlay)?;
                    let mq = self.kwarg_int(args, "min_quality", 0, overlay)?;
                    return Ok(NGLessObject::Read(fastq::substrim(mq, &r)));
                }
                "endstrim" => {
                    let r = self.eval_read(var, overlay)?;
                    let mq = self.kwarg_int(args, "min_quality", 0, overlay)?;
                    let ends = self.kwarg_symbol(args, "from_ends", "both", overlay)?;
                    let ends = match ends.as_str() {
                        "both" => fastq::EndstrimEnds::Both,
                        "3" => fastq::EndstrimEnds::Three,
                        "5" => fastq::EndstrimEnds::Five,
                        other => {
                            return Err(NgError::script(format!(
                                "Illegal argument for `from_ends`: {other}"
                            )))
                        }
                    };
                    return Ok(NGLessObject::Read(fastq::endstrim(ends, mq, &r)));
                }
                "smoothtrim" => {
                    let r = self.eval_read(var, overlay)?;
                    let mq = self.kwarg_int(args, "min_quality", 0, overlay)?;
                    let w = self.kwarg_int(args, "window", 0, overlay)?;
                    return Ok(NGLessObject::Read(fastq::smoothtrim(w, mq, &r)));
                }
                _ => {}
            }
        }
        self.eval(e, overlay)
    }

    fn eval_read(
        &self,
        e: &Expression,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<ShortRead> {
        match self.eval(e, overlay)? {
            NGLessObject::Read(r) => Ok(r),
            other => Err(NgError::should_not_occur(format!(
                "Expected a read, got {other:?}"
            ))),
        }
    }

    fn kwarg_int(
        &self,
        args: &[(Variable, Expression)],
        name: &str,
        default: i32,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<i32> {
        for (Variable(v), e) in args {
            if v == name {
                return match self.eval(e, overlay)? {
                    NGLessObject::Integer(i) => Ok(i as i32),
                    other => Err(NgError::script(format!(
                        "Argument `{name}` should be an integer, got {other:?}"
                    ))),
                };
            }
        }
        Ok(default)
    }

    fn kwarg_symbol(
        &self,
        args: &[(Variable, Expression)],
        name: &str,
        default: &str,
        overlay: Option<(&str, &NGLessObject)>,
    ) -> NgResult<String> {
        for (Variable(v), e) in args {
            if v == name {
                return match self.eval(e, overlay)? {
                    NGLessObject::Symbol(s) => Ok(s),
                    other => Err(NgError::script(format!(
                        "Argument `{name}` should be a symbol, got {other:?}"
                    ))),
                };
            }
        }
        Ok(default.to_string())
    }
}

fn execute_function(
    f: &FuncName,
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    match f.0.as_str() {
        "print" => execute_print(expr),
        "println" => {
            execute_print(expr)?;
            execute_print(&NGLessObject::String("\n".into()))
        }
        "read_int" => execute_read_int(expr, args),
        "read_double" => execute_read_double(expr, args),
        "readlines" => execute_readlines(expr),
        "__assert" => match expr {
            NGLessObject::Bool(true) => Ok(NGLessObject::Void),
            NGLessObject::Bool(false) => Err(NgError::script("Assert failed")),
            _ => Err(NgError::should_not_occur(
                "Assert did not receive a boolean!",
            )),
        },
        other => Err(NgError::script(format!(
            "Interpretation of function `{other}` is not implemented in this build yet."
        ))),
    }
}

/// Common encoding of a list of files: the shared encoding if they all agree, else Sanger
/// (mirrors the `outenc` computation in `executePreprocess`).
fn output_encoding(files: &[FastQFilePath]) -> fastq::FastQEncoding {
    match files.split_first() {
        None => fastq::FastQEncoding::Sanger,
        Some((first, rest)) if rest.iter().all(|f| f.encoding == first.encoding) => first.encoding,
        _ => fastq::FastQEncoding::Sanger,
    }
}

/// Read a (possibly compressed) FASTQ file into memory.
fn read_fastq_text(path: &str) -> NgResult<String> {
    crate::compression::read_to_string(path)
}

/// A buffered writer over a fresh plain-SAM temp file, for streaming `select` output line-by-line.
fn sam_temp_writer(path: &Path) -> NgResult<std::io::BufWriter<std::fs::File>> {
    let f = std::fs::File::create(path).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write temp file {}: {e}", path.display()),
        )
    })?;
    Ok(std::io::BufWriter::new(f))
}

/// Error wrapper for a failed SAM write.
fn sam_write_err(e: std::io::Error) -> NgError {
    NgError::new(
        NgErrorType::SystemError,
        format!("Could not write SAM output: {e}"),
    )
}

/// Read a SAM file into memory. BAM is decoded via samtools (mirrors `samBamConduit`); gzip is
/// transparent.
fn read_sam_text(path: &str) -> NgResult<String> {
    if path.ends_with(".bam") {
        return crate::samtools::bam_to_sam_text(path);
    }
    crate::compression::read_to_string(path)
}

/// Say which line of the script was executing when a runtime error occurred, unless the message
/// already mentions it (or the error is not a failure).
fn with_script_line(e: NgError, lno: usize) -> NgError {
    // A message that already names a script line ("used in line 7", "Index access on line 2")
    // is more precise than the line of the enclosing statement.
    let names_a_line = ["in line ", "on line "].iter().any(|p| {
        e.message.match_indices(p).any(|(i, _)| {
            e.message[i + p.len()..]
                .chars()
                .next()
                .is_some_and(|c| c.is_ascii_digit())
        })
    });
    if matches!(
        e.kind,
        NgErrorType::NoErrorExit | NgErrorType::ShouldNotOccur
    ) || names_a_line
    {
        return e;
    }
    let msg = format!(
        "{}\n(while executing line {lno} of the script)",
        e.message.trim_end()
    );
    NgError::new(e.kind, msg)
}

/// Stream a read set as a single interleaved FASTQ byte stream into `out`, for `bwa mem -p`
/// (mirrors `interleaveFQs`): each pair is emitted record-by-record (mate 1's record, then
/// mate 2's), re-normalised to LF line endings; the singleton files are then appended verbatim
/// (decompressed). Bounded memory — at most a few lines are held at once. Both mates of a pair
/// must have the same number of lines.
pub(crate) fn write_interleaved<W: Write>(rs: &ReadSet, out: &mut W) -> NgResult<()> {
    write_interleaved_inner(rs, out)
}

/// Like [`write_interleaved`], but when `total_reads` is known draws a mapping progress bar driven
/// by the newlines streamed to the mapper (mirrors `interleaveFQs'`/`progressFQ` in `Bwa.hs`). When
/// `total_reads` is `None` (the count was not cached) it streams without a bar, exactly as the
/// Haskell code falls back to plain `interleaveFQs`.
pub(crate) fn write_interleaved_progress<W: Write>(
    rs: &ReadSet,
    out: &mut W,
    total_reads: Option<u64>,
) -> NgResult<()> {
    match total_reads {
        Some(ts) => {
            let mut pw = crate::progress::ProgressWriter::new(out, "Mapping FASTQ files", 80, ts);
            write_interleaved_inner(rs, &mut pw)
        }
        None => write_interleaved_inner(rs, out),
    }
}

fn write_interleaved_inner<W: Write>(rs: &ReadSet, out: &mut W) -> NgResult<()> {
    let werr = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write interleaved reads: {e}"),
        )
    };
    // Read one line (newline-stripped, `\r\n`-aware) from a boxed reader; `None` at EOF.
    fn read_one(it: &mut dyn std::io::BufRead) -> NgResult<Option<String>> {
        let mut s = String::new();
        let n = it.read_line(&mut s).map_err(|e| {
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
    let take4 = |it: &mut dyn std::io::BufRead| -> NgResult<Vec<String>> {
        let mut v = Vec::with_capacity(4);
        for _ in 0..4 {
            match read_one(it)? {
                Some(l) => v.push(l),
                None => break,
            }
        }
        Ok(v)
    };
    for (f1, f2) in &rs.pairs {
        let mut a = crate::compression::open_read(&f1.path.to_string_lossy())?;
        let mut b = crate::compression::open_read(&f2.path.to_string_lossy())?;
        let names = fastq::MateNameCheck::new(&f1.path, &f2.path);
        loop {
            let q1 = take4(&mut *a).map_err(fastq::in_file(&f1.path))?;
            let q2 = take4(&mut *b).map_err(fastq::in_file(&f2.path))?;
            if q1.is_empty() && q2.is_empty() {
                break;
            }
            if q1.len() != q2.len() {
                return Err(NgError::new(
                    NgErrorType::DataError,
                    format!(
                        "Paired-end FastQ files have a different number of reads: '{}' and '{}' \
                         do not end together (the files may be truncated or not actually paired)",
                        f1.path.display(),
                        f2.path.display()
                    ),
                ));
            }
            if let (Some(h1), Some(h2)) = (q1.first(), q2.first()) {
                names.check(h1, h2);
            }
            for l in q1.iter().chain(q2.iter()) {
                out.write_all(l.as_bytes()).map_err(werr)?;
                out.write_all(b"\n").map_err(werr)?;
            }
        }
    }
    for s in &rs.singletons {
        std::io::copy(
            &mut crate::compression::open_read(&s.path.to_string_lossy())?,
            out,
        )
        .map_err(werr)?;
    }
    Ok(())
}

/// Candidate paths for a FASTA reference under the search path (mirrors `expandPath'`). With no
/// `<...>` placeholder the path is used as-is; otherwise, for each search-path entry, the
/// placeholder is resolved (supporting `name=/path` entries) and joined with the remainder.
pub(crate) fn expand_path_candidates(fbase: &str, search: &[String]) -> Vec<String> {
    match find_angle_group(fbase) {
        None => vec![fbase.to_string()],
        Some((start, end, code)) => {
            // The remainder is the path with the `<...>` removed and any leading slashes dropped.
            let mut rest = String::new();
            rest.push_str(&fbase[..start]);
            rest.push_str(&fbase[end..]);
            let fbase2 = rest.trim_start_matches('/').to_string();
            search
                .iter()
                .filter_map(|p| {
                    let base = simplify_search(&code, p)?;
                    Some(Path::new(&base).join(&fbase2).to_string_lossy().to_string())
                })
                .collect()
        }
    }
}

/// Find the first `<...>` placeholder in `fbase`, returning `(start, end, code)` where the
/// bracketed `code` is an (optionally empty) identifier. Returns `None` if there is no such
/// well-formed placeholder (matching the `<(@{%id})?>` regex used in Haskell).
fn find_angle_group(fbase: &str) -> Option<(usize, usize, String)> {
    let bytes = fbase.as_bytes();
    let start = fbase.find('<')?;
    let mut i = start + 1;
    while i < bytes.len() && (bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_') {
        i += 1;
    }
    if i < bytes.len() && bytes[i] == b'>' {
        let code = fbase[start + 1..i].to_string();
        Some((start, i + 1, code))
    } else {
        None
    }
}

/// Resolve one search-path entry for a placeholder named `code` (mirrors `simplify`): a plain
/// directory is used directly; a `name=/path` entry matches only when `name == code`.
fn simplify_search(code: &str, path: &str) -> Option<String> {
    if !path.contains('=') {
        Some(path.to_string())
    } else {
        path.strip_prefix(&format!("{code}=")).map(String::from)
    }
}

/// One FASTA record, kept as its (LF-normalised) text plus the length of its sequence in bases.
struct FaSeq {
    record: String,
    length: i64,
}

/// Parse FASTA text into records, preserving each record's lines (mirrors `faConduit` closely
/// enough for splitting: sequence length is the number of sequence bases).
fn parse_fasta(text: &str) -> Vec<FaSeq> {
    let mut out = Vec::new();
    let mut cur: Option<FaSeq> = None;
    for line in text.lines() {
        if line.starts_with('>') {
            if let Some(s) = cur.take() {
                out.push(s);
            }
            cur = Some(FaSeq {
                record: format!("{line}\n"),
                length: 0,
            });
        } else if let Some(s) = cur.as_mut() {
            s.record.push_str(line);
            s.record.push('\n');
            s.length += line.len() as i64;
        }
    }
    if let Some(s) = cur {
        out.push(s);
    }
    out
}

/// Split a FASTA file into blocks of at most `block_size` megabases, writing `<ofile_base>.<n>.fna`
/// chunks (mirrors `splitFASTA`/`splitWriter`). A sequence longer than the block size is placed
/// alone in its own chunk (NGLess never splits a single sequence).
fn split_fasta(block_size: i64, ifile: &str, ofile_base: &str) -> NgResult<Vec<String>> {
    let text = read_fastq_text(ifile)?;
    let seqs = parse_fasta(&text);
    let max_bps = 1_000_000 * block_size;
    let mut chunks = Vec::new();
    let mut idx = 0;
    let mut n = 0;
    while idx < seqs.len() {
        let f = format!("{ofile_base}.{n}.fna");
        let mut content = String::new();
        content.push_str(&seqs[idx].record);
        let mut sofar = seqs[idx].length;
        let first_fits = seqs[idx].length <= max_bps;
        if !first_fits {
            crate::output::warn(
                0,
                &format!(
                    "While splitting file '{ifile}': a sequence is {} bases long (longer than the \
                     block size). Note that NGLess does not split sequences.",
                    seqs[idx].length
                ),
            );
        }
        idx += 1;
        if first_fits {
            while idx < seqs.len() && seqs[idx].length + sofar <= max_bps {
                content.push_str(&seqs[idx].record);
                sofar += seqs[idx].length;
                idx += 1;
            }
        }
        std::fs::write(&f, content).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write split file {f}: {e}"),
            )
        })?;
        chunks.push(f);
        n += 1;
    }
    Ok(chunks)
}

/// Merge the partial SAM files of block mapping into `out` (see `Interpreter::merge_sam_files`),
/// streaming: only one read group per input is held in memory at a time. The inputs are
/// read-name-synchronised (every partial was mapped from the same reads, in the same order), so the
/// i-th read group of every input is merged into the i-th output group.
///
/// The output is every input's header lines (input by input), then the merged groups. Each input's
/// *leading* header lines are written up front; should an input have header lines after its first
/// alignment (not valid SAM, but accepted), the output is rewritten at the end to keep all the
/// headers first, via a temporary file from `temp`.
fn merge_sam_files_to(
    partials: &[PathBuf],
    out_path: &Path,
    temp: &crate::tempfiles::TempFiles,
) -> NgResult<()> {
    let io_err = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not write merged SAM {}: {e}", out_path.display()),
        )
    };
    struct Input {
        groups: sam::SamGroups,
        headers: Vec<String>,
        late_headers: bool,
    }
    impl Input {
        /// The next read group (as its parsed records), collecting any header lines on the way.
        fn next_group(&mut self) -> NgResult<Option<Vec<SamLine>>> {
            for item in self.groups.by_ref() {
                match item? {
                    SamItem::Header(h) => {
                        self.late_headers = true;
                        self.headers.push(h);
                    }
                    SamItem::Data(g) => return Ok(Some(g.into_iter().map(|(s, _)| s).collect())),
                }
            }
            Ok(None)
        }
    }

    let mut inputs = Vec::with_capacity(partials.len());
    let mut current: Vec<Option<Vec<SamLine>>> = Vec::with_capacity(partials.len());
    for p in partials {
        let mut input = Input {
            groups: group_sam_stream(&p.to_string_lossy(), true)?,
            headers: Vec::new(),
            late_headers: false,
        };
        let first = input.next_group()?;
        // Headers before the first group are the leading ones, not late ones.
        input.late_headers = false;
        current.push(first);
        inputs.push(input);
    }

    let mut out = std::io::BufWriter::with_capacity(
        1 << 20,
        std::fs::File::create(out_path).map_err(io_err)?,
    );
    for input in &inputs {
        for h in &input.headers {
            out.write_all(h.as_bytes()).map_err(io_err)?;
            out.write_all(b"\n").map_err(io_err)?;
        }
    }
    let leading_headers: Vec<usize> = inputs.iter().map(|i| i.headers.len()).collect();

    loop {
        let n_done = current.iter().filter(|g| g.is_none()).count();
        if n_done == current.len() {
            break;
        }
        if n_done > 0 {
            return Err(NgError::new(
                NgErrorType::DataError,
                "Merging unsynced SAM files (not implemented yet)".to_string(),
            ));
        }
        let combined: Vec<SamLine> = current.iter_mut().flat_map(|g| g.take().unwrap()).collect();
        for l in merge_sam_group(&combined)? {
            out.write_all(encode_sam_line(&l).as_bytes())
                .map_err(io_err)?;
            out.write_all(b"\n").map_err(io_err)?;
        }
        for (input, g) in inputs.iter_mut().zip(current.iter_mut()) {
            *g = input.next_group()?;
        }
    }
    out.flush().map_err(io_err)?;
    drop(out);

    if inputs.iter().any(|i| i.late_headers) {
        // Rewrite as all the headers, then the merged groups (which follow the leading headers).
        let skip: u64 = inputs
            .iter()
            .zip(&leading_headers)
            .flat_map(|(i, &n)| &i.headers[..n])
            .map(|h| h.len() as u64 + 1)
            .sum();
        let tmp = temp.new_file("selected_", "sam")?;
        {
            let mut w = std::io::BufWriter::new(std::fs::File::create(&tmp).map_err(io_err)?);
            for input in &inputs {
                for h in &input.headers {
                    w.write_all(h.as_bytes()).map_err(io_err)?;
                    w.write_all(b"\n").map_err(io_err)?;
                }
            }
            let mut body = std::fs::File::open(out_path).map_err(io_err)?;
            std::io::Seek::seek(&mut body, std::io::SeekFrom::Start(skip)).map_err(io_err)?;
            std::io::copy(&mut body, &mut w).map_err(io_err)?;
            w.flush().map_err(io_err)?;
        }
        std::fs::rename(&tmp, out_path).map_err(io_err)?;
        temp.remove_if_temporary(&tmp);
    }
    Ok(())
}

/// Merge the alignment records of one read across block-partial files, keeping the best match(es)
/// (mirrors `mergeSAMGroups MSBestOnly` with the post-1.1 behaviour). Records are partitioned into
/// first-in-pair, second-in-pair and singleton, and within each partition only the alignments with
/// the maximal `matchSize - NM` are kept (unaligned reads pass through a single representative).
fn merge_sam_group(combined: &[SamLine]) -> NgResult<Vec<SamLine>> {
    let mut g1 = Vec::new();
    let mut g2 = Vec::new();
    let mut gs = Vec::new();
    // The Haskell `foldl (\... s -> (s:g1, ...)) ([],[],[])` *prepends*, so each partition ends
    // up reversed relative to the input order; mirror that to keep output ordering identical.
    for s in combined.iter().rev() {
        if s.is_first_in_pair() {
            g1.push(s.clone());
        } else if s.is_second_in_pair() {
            g2.push(s.clone());
        } else {
            gs.push(s.clone());
        }
    }
    let mut out = Vec::new();
    for sub in [g1, g2, gs] {
        out.extend(pick_best(sub));
    }
    Ok(out)
}

/// Pick the best-scoring alignments from a partition (mirrors `group`/`pick`): if none are
/// aligned, keep the first record; otherwise keep every aligned record whose `matchSize - NM` is
/// maximal.
fn pick_best(group: Vec<SamLine>) -> Vec<SamLine> {
    if group.is_empty() {
        return group;
    }
    let aligned: Vec<&SamLine> = group.iter().filter(|s| s.is_aligned()).collect();
    if aligned.is_empty() {
        return vec![group[0].clone()];
    }
    let match_value = |s: &SamLine| s.match_size(true).unwrap_or(0) - s.int_tag("NM").unwrap_or(0);
    let best = aligned.iter().map(|s| match_value(s)).max().unwrap();
    group
        .into_iter()
        .filter(|s| s.is_aligned() && match_value(s) == best)
        .collect()
}

/// Produce the output lines for one filtered group in the `select` *call* form (mirrors
/// `reinjectSequencesIfNeeded`): when the survivors lost their sequence, reinject it and re-encode
/// every line; otherwise emit the original raw lines unchanged.
fn reinject_call(
    orig: &[(SamLine, String)],
    filtered: Vec<(SamLine, String)>,
) -> NgResult<Vec<String>> {
    let filtered_lines: Vec<SamLine> = filtered.iter().map(|(s, _)| s.clone()).collect();
    if select::needs_reinject(&filtered_lines) {
        let orig_lines: Vec<SamLine> = orig.iter().map(|(s, _)| s.clone()).collect();
        let reinjected = select::reinject_sequences(&orig_lines, &filtered_lines)?;
        Ok(reinjected.iter().map(encode_sam_line).collect())
    } else {
        Ok(filtered.into_iter().map(|(_, line)| line).collect())
    }
}

/// The outcome of reconstructing reads for one read-name group (mirrors `FQResult`).
enum FQResult {
    None,
    Single(String),
    Paired(String, String),
}

/// Reconstruct FASTQ text for one read-name group (mirrors `asFQ`). Each mate's sequence is
/// taken from its primary record, falling back to a secondary record that carries the sequence.
/// Supplementary records are never used: their sequence is often hard-clipped (only the part of
/// the read in that alignment), and they used to make the whole read disappear, as a single-end
/// read with a supplementary alignment then had two records and neither was tagged as a mate.
fn as_fq(group: &[&SamLine]) -> FQResult {
    let mut candidates: Vec<&SamLine> = group
        .iter()
        .copied()
        .filter(|l| l.has_sequence() && !l.is_supplementary())
        .collect();
    // Stable sort: primary records first, otherwise in file order.
    candidates.sort_by_key(|l| l.is_secondary());
    let mate1 = candidates.iter().find(|l| l.is_first_in_pair());
    let mate2 = candidates.iter().find(|l| l.is_second_in_pair());
    match (mate1, mate2) {
        (Some(a), Some(b)) => FQResult::Paired(as_fq1(a), as_fq1(b)),
        (Some(a), None) | (None, Some(a)) => FQResult::Single(as_fq1(a)),
        (None, None) => match candidates.first() {
            Some(l) => FQResult::Single(as_fq1(l)),
            None => FQResult::None,
        },
    }
}

/// Name of a parallel-module list entry: the string itself, or a read set's name (mirrors the
/// `readSetOrTypeError`/`stringOrTypeError` handling in `executeLock1OrForAll`/`executeCollect`).
fn entry_name(v: &NGLessObject) -> NgResult<String> {
    match v {
        NGLessObject::String(s) => Ok(s.clone()),
        NGLessObject::ReadSet { name, .. } => Ok(name.clone()),
        other => Err(NgError::should_not_occur(format!(
            "Expected a string or readset, got {other:?}"
        ))),
    }
}

/// Look up a required-string keyword argument.
fn string_arg(args: &[(String, NGLessObject)], name: &str) -> Option<String> {
    match lookup_arg(args, name) {
        Some(NGLessObject::String(s)) => Some(s.clone()),
        _ => None,
    }
}

/// `sanitizePath`: replace `/` and `\` with `_` so an entry name is safe as a lock filename.
fn sanitize_path(s: &str) -> String {
    s.chars()
        .map(|c| if c == '/' || c == '\\' { '_' } else { c })
        .collect()
}

/// Sanitize the entries of a `lock1`/`run_for_all`/`collect` list, failing if two of them would
/// share a sanitized name. The sanitized name keys the lock, `.finished`/`.failed` markers and
/// collect partials, so a collision (`a/b` and `a_b`) would silently skip a sample or reuse its
/// partial for another. Repeated entries are rejected too: they would also yield one lock for
/// two jobs and a duplicated column in `collect()`. The names themselves are not changed, so lock
/// directories written by earlier versions remain valid.
fn sanitize_entries(funcname: &str, names: &[String]) -> NgResult<Vec<String>> {
    use std::collections::hash_map::Entry;
    use std::collections::HashMap;
    let sane: Vec<String> = names.iter().map(|n| sanitize_path(n)).collect();
    let mut seen: HashMap<&str, usize> = HashMap::new();
    for (i, s) in sane.iter().enumerate() {
        match seen.entry(s.as_str()) {
            Entry::Vacant(v) => {
                v.insert(i);
            }
            Entry::Occupied(o) => {
                let j = *o.get();
                let msg = if names[i] == names[j] {
                    format!(
                        "{funcname}: the entry '{}' appears more than once in the list (positions {} and {}). Each entry must be unique.",
                        names[i],
                        j + 1,
                        i + 1
                    )
                } else {
                    format!(
                        "{funcname}: the entries '{}' and '{}' cannot be told apart, as both are stored as '{s}' (NGLess replaces '/' and '\\' by '_' in file names). Please rename one of them.",
                        names[j], names[i]
                    )
                };
                return Err(NgError::new(NgErrorType::DataError, msg));
            }
        }
    }
    Ok(sane)
}

/// Claim a lock in `lockdir` for the first available entry (mirrors `getLock`). Candidates are
/// tried in three passes, matching Haskell: first entries that are neither locked nor failed, then
/// (stale-)locked ones, and finally previously-failed ones. Each candidate is claimed through the
/// shared `lockfile::acquire_lock`, which atomically creates `<entry>.lock` with `O_CREAT|O_EXCL`
/// and reclaims a stale lock — one older than an hour, the `getLock'` `maxAge` — so a crashed peer
/// does not block forever; a held, fresh lock makes it return `None`, moving on to the next entry.
/// Returns the chosen index and its [`LockGuard`], which the caller keeps alive for the run.
///
/// The progress/diagnostic lines mirror `getLock`'s `outputListLno'` output (`lno` is the current
/// script line). When no lock can be obtained because every job is finished or running, the return
/// is a [`NgErrorType::NoErrorExit`] — Haskell's `NGError NoErrorExit`, which exits *successfully*
/// (the message is already printed) rather than as a fatal error.
fn get_lock(
    lockdir: &str,
    sane: &[String],
    lno: usize,
) -> NgResult<(usize, crate::lockfile::LockGuard)> {
    use crate::lockfile::{acquire_lock, LockParameters, WhenExistsStrategy};
    use std::collections::HashSet;
    let existing: HashSet<String> = std::fs::read_dir(lockdir)
        .map(|rd| {
            rd.filter_map(|e| e.ok())
                .map(|e| e.file_name().to_string_lossy().to_string())
                .collect()
        })
        .unwrap_or_default();

    let has = |name: &str, ext: &str| existing.contains(&format!("{name}.{ext}"));

    // Partition the entries the way `getLock` does. `notfinished` is every entry without a
    // `.finished` marker; within it, `locked`/`failed` are those that additionally carry a `.lock`
    // or `.failed` file, and `notfailed` is the remainder (neither locked nor failed).
    let notfinished: Vec<usize> = (0..sane.len())
        .filter(|&i| !has(&sane[i], "finished"))
        .collect();
    if notfinished.is_empty() {
        crate::output::info(lno, "All jobs are finished");
        return Err(NgError::new(
            NgErrorType::NoErrorExit,
            "All jobs are finished",
        ));
    }
    let locked: Vec<usize> = notfinished
        .iter()
        .copied()
        .filter(|&i| has(&sane[i], "lock"))
        .collect();
    let failed: Vec<usize> = notfinished
        .iter()
        .copied()
        .filter(|&i| has(&sane[i], "failed"))
        .collect();
    let notfailed: Vec<usize> = notfinished
        .iter()
        .copied()
        .filter(|&i| !has(&sane[i], "lock") && !has(&sane[i], "failed"))
        .collect();

    crate::output::trace(lno, &format!("Looking for a lock in '{lockdir}'"));
    crate::output::trace(
        lno,
        &format!(
            "Total number of tasks to run is {} (total not finished (including locked & failed): {} ; locked: {} ; failed: {}).",
            sane.len(),
            notfinished.len(),
            locked.len(),
            failed.len()
        ),
    );

    // Try to claim entry `i` (the `name` is the sanitized entry). A held, fresh lock makes
    // `acquire_lock` return `None`, so the caller moves on to the next candidate.
    let try_claim = |i: usize| -> NgResult<Option<(usize, crate::lockfile::LockGuard)>> {
        let name = &sane[i];
        let params = LockParameters {
            lock_fname: PathBuf::from(format!("{lockdir}/{name}.lock")),
            // One hour: lock files are mtime-refreshed every ten minutes while healthy, so an older
            // one signals a crashed process (mirrors `getLock'`).
            max_age: Duration::from_secs(60 * 60),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: true,
        };
        if let Some(guard) = acquire_lock(params)? {
            // Recheck `.finished` under the lock: a peer may have finished (and released the lock)
            // between our directory scan and the acquire (mirrors the `doesFileExist finishedName`
            // recheck in `getLock'`).
            if Path::new(&format!("{lockdir}/{name}.finished")).exists() {
                drop(guard);
                return Ok(None);
            }
            return Ok(Some((i, guard)));
        }
        Ok(None)
    };

    // Pass 1: entries that are neither locked nor failed (`getLock'` over `notfailed`).
    for &i in &notfailed {
        if let Some(v) = try_claim(i)? {
            return Ok(v);
        }
    }

    // Pass 2: (stale-)locked entries — `acquire_lock`'s `max_age` reclaims any whose owner crashed.
    crate::output::info(
        lno,
        "All tasks locked or failed. Checking for stale locks...",
    );
    for &i in &locked {
        if let Some(v) = try_claim(i)? {
            return Ok(v);
        }
    }

    if failed.is_empty() {
        crate::output::info(lno, "All jobs appear to be finished or running");
        return Err(NgError::new(
            NgErrorType::NoErrorExit,
            "All jobs are finished or running",
        ));
    }

    // Pass 3: retry previously-failed entries (Haskell randomizes this order only to reduce
    // concurrent-process contention; order does not affect correctness, so we go in order).
    crate::output::info(
        lno,
        "All tasks locked or failed and there are no stale locks.",
    );
    crate::output::info(
        lno,
        "Will retry some failed tasks, but it is possible that this will fail again.",
    );
    crate::output::info(lno, &format!("Failed logs are in directory '{lockdir}'"));
    for &i in &failed {
        if let Some(v) = try_claim(i)? {
            return Ok(v);
        }
    }

    let msg = if notfailed.is_empty() {
        "All jobs are finished".to_string()
    } else if failed.is_empty() {
        "Jobs appear to be running".to_string()
    } else {
        format!(
            "Jobs are either locked or failed. Check directory '{lockdir}' for more information"
        )
    };
    crate::output::warn(lno, &format!("Could get a lock for any file: {msg}"));
    Err(NgError::new(NgErrorType::NoErrorExit, msg))
}

/// `__paste()` (mirrors `executePaste`): merge a set of counts files into `ofile`.
fn execute_paste(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
    temp: &crate::tempfiles::TempFiles,
) -> NgResult<NGLessObject> {
    eprintln!("Calling __paste which is an internal function, exposed for testing only");
    let inputs: Vec<String> = match expr {
        NGLessObject::List(items) => items
            .iter()
            .map(|i| match i {
                NGLessObject::String(s) => Ok(s.clone()),
                other => Err(NgError::script(format!(
                    "__concat argument: expected a string, got {other:?}"
                ))),
            })
            .collect::<NgResult<Vec<_>>>()?,
        other => {
            return Err(NgError::script(format!(
                "Bad call to test function __paste: {other:?}"
            )))
        }
    };
    let ofile = string_arg(args, "ofile")
        .ok_or_else(|| NgError::script("__paste arguments: ofile is required"))?;
    let headers: Vec<String> = match lookup_arg(args, "headers") {
        Some(NGLessObject::List(items)) => items
            .iter()
            .map(|i| match i {
                NGLessObject::String(s) => Ok(s.clone()),
                other => Err(NgError::script(format!(
                    "__paste headers: expected a string, got {other:?}"
                ))),
            })
            .collect::<NgResult<Vec<_>>>()?,
        _ => return Err(NgError::script("__paste arguments: headers is required")),
    };
    // `matching_rows` is accepted for parity with Haskell, but not needed: the merge by index is
    // correct either way.
    crate::paste::paste_counts(&ofile, false, &[], &headers, &inputs, temp)?;
    Ok(NGLessObject::Void)
}

/// Copy `src` to `dst` (decompressing and recompressing by extension), atomically and durably:
/// through a temporary sibling that is `fsync`ed and then renamed (as `collect()` needs for its
/// partial files, which concurrent runs read).
fn copy_durably(src: &str, dst: &str) -> NgResult<()> {
    crate::compression::write_atomically(dst, |target| {
        let err = |e: std::io::Error| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not write {dst}: {e}"),
            )
        };
        let mut r = crate::compression::open_read(src)?;
        let mut w = crate::compression::StreamWriter::create_at(target, dst)?;
        std::io::copy(&mut r, &mut w).map_err(err)?;
        w.finish()?;
        std::fs::File::open(target)
            .and_then(|f| f.sync_all())
            .map_err(err)
    })
}

/// Run an external command, inheriting stderr, and fail with a clear error on a non-zero exit or
/// a missing binary (mirrors `Utils.Process.runProcess`).
fn run_subprocess(bin: &str, args: &[String], label: &str) -> NgResult<()> {
    let status = std::process::Command::new(bin)
        .args(args)
        .stdout(std::process::Stdio::null())
        .status()
        .map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not run {label} ('{bin}'): {e}"),
            )
        })?;
    if !status.success() {
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!("{label} ('{bin}') failed with exit status {status}"),
        ));
    }
    Ok(())
}

/// Format one SAM record as a 4-line FASTQ record (mirrors `asFQ1`).
fn as_fq1(l: &SamLine) -> String {
    format!("@{}\n{}\n+\n{}\n", l.qname, l.seq, l.qual)
}

/// The extension for preprocess's temporary outputs: zstd by default, or the compression of
/// `final_ofile`, the file a later `write()` will move them to (see `__final_output_name`). Under
/// `--subsample` a single-end write appends `.subsampled` to the name, so the hint is not used.
fn preprocess_temp_ext(final_ofile: Option<&str>, subsample: bool) -> &'static str {
    use crate::compression::{detect, Compress};
    match final_ofile {
        Some(o) if !subsample && o != "/dev/stdout" => match detect(o) {
            Compress::None => "fq",
            Compress::Gzip => "fq.gz",
            Compress::Bzip2 => "fq.bz2",
            Compress::Xz => "fq.xz",
            Compress::Zstd => "fq.zst",
        },
        _ => "fq.zst",
    }
}

/// `write(rs, ofile=...)`: write the read set's current file(s) to `ofile` (mirrors
/// `executeWrite` of an `NGOReadSet`). A single-end set goes straight to `ofile`; a paired set
/// produces `<base>.pair.1.<ext>` / `.pair.2.<ext>` (and `.singles.<ext>` when singletons
/// remain). For an un-preprocessed single-end set this reproduces the input byte-for-byte.
fn execute_write(
    expr: &NGLessObject,
    args: &[(String, NGLessObject)],
    script_text: &str,
    subsample: bool,
    can_move: bool,
    temp_files: &crate::tempfiles::TempFiles,
) -> NgResult<NGLessObject> {
    let mut ofile = match lookup_arg(args, "ofile") {
        Some(NGLessObject::String(s)) => s.clone(),
        _ => {
            return Err(NgError::script(
                "write: argument `ofile` (a string) is required",
            ))
        }
    };
    // Under `--subsample`, the output name gains a `.subsampled` marker that `format_fq_oname`
    // moves before the extension (mirrors the `subpostfix` in `parseWriteOptions`). STDOUT is not
    // renamed (`/dev/stdout.subsampled` cannot be written).
    if subsample && ofile != crate::compression::STDOUT_PATH {
        ofile.push_str(".subsampled");
    }
    let format_flags = match lookup_arg(args, "format_flags") {
        Some(NGLessObject::Symbol(s)) => Some(s.clone()),
        _ => None,
    };
    match expr {
        // `format_flags={interleaved}`: stream the interleaved pairs (then singletons) to a single
        // output, which may be STDOUT (`/dev/stdout`). Mirrors the `interleaveFQs` branch of
        // `executeWrite`; no per-mate filename derivation (so no extension check on STDOUT).
        NGLessObject::ReadSet { readset, .. } if format_flags.as_deref() == Some("interleaved") => {
            crate::compression::write_atomically(&ofile, |target| {
                let mut w = crate::compression::StreamWriter::create_at(target, &ofile)?;
                write_interleaved(readset, &mut w)?;
                w.finish()
            })?;
            Ok(NGLessObject::String(ofile))
        }
        NGLessObject::ReadSet { readset, .. } => {
            if readset.pairs.is_empty() {
                let files: Vec<&FastQFilePath> = readset.singletons.iter().collect();
                write_fq_files(&files, &ofile, can_move, temp_files)?;
            } else {
                // Build the 2-3 independent output jobs (pair.1, pair.2, and singles when
                // present). Each reads distinct inputs and writes a distinct output, so they
                // carry no data dependency and can run concurrently.
                let f1: Vec<&FastQFilePath> = readset.pairs.iter().map(|(a, _)| a).collect();
                let f2: Vec<&FastQFilePath> = readset.pairs.iter().map(|(_, b)| b).collect();
                let mut jobs: Vec<(Vec<&FastQFilePath>, String)> = vec![
                    (f1, format_fq_oname(&ofile, "pair.1")?),
                    (f2, format_fq_oname(&ofile, "pair.2")?),
                ];
                if !readset.singletons.is_empty() {
                    let f3: Vec<&FastQFilePath> = readset.singletons.iter().collect();
                    jobs.push((f3, format_fq_oname(&ofile, "singles")?));
                }
                write_fq_files_parallel(&jobs, can_move, temp_files)?;
            }
            Ok(NGLessObject::String(ofile))
        }
        NGLessObject::Counts(path) => {
            write_counts(path, &ofile, args, script_text, can_move, temp_files)?;
            Ok(NGLessObject::String(ofile))
        }
        // A sequence set (assemble contigs) or a plain filename (orf_find output) is copied to the
        // destination, recompressing only if the extension demands it (mirrors `moveOrCopyCompress`).
        NGLessObject::SequenceSet(path) | NGLessObject::Filename(path) => {
            move_or_copy_compress(Path::new(path), &ofile, can_move, temp_files)?;
            Ok(NGLessObject::String(ofile))
        }
        // Plain values (e.g., from `ngless -pe '1 + 2'`) can only be written to STDOUT: one value
        // per line, formatted as `println` would.
        other if ofile == "/dev/stdout" => {
            let text = plain_value_lines(other).ok_or_else(|| {
                NgError::script(format!("Cannot write {} to STDOUT.", type_label(other)))
            })?;
            std::io::stdout()
                .lock()
                .write_all(text.as_bytes())
                .map_err(|e| NgError::new(NgErrorType::SystemError, e.to_string()))?;
            Ok(NGLessObject::String(ofile))
        }
        other => Err(NgError::script(format!(
            "write of {} is not implemented in this build yet.",
            type_label(other)
        ))),
    }
}

/// Text for writing a plain value (string, number, boolean, or a list of these) to STDOUT, one
/// value per line. `None` for any other value.
fn plain_value_lines(v: &NGLessObject) -> Option<String> {
    let one = |v: &NGLessObject| -> Option<String> {
        match v {
            NGLessObject::String(s) => Some(s.clone()),
            NGLessObject::Integer(i) => Some(i.to_string()),
            NGLessObject::Double(d) => Some(show_double(*d)),
            NGLessObject::Bool(b) => Some(if *b { "True" } else { "False" }.to_string()),
            _ => None,
        }
    };
    match v {
        NGLessObject::List(xs) => xs.iter().map(|x| one(x).map(|s| s + "\n")).collect(),
        other => one(other).map(|s| s + "\n"),
    }
}

/// Derive a per-mate output name from a base name and an insert (mirrors `_formatFQOname`):
/// `output.fq` + `pair.1` -> `output.pair.1.fq`.
fn format_fq_oname(base: &str, insert: &str) -> NgResult<String> {
    if let Some(stripped) = base.strip_suffix(".subsampled") {
        return format_fq_oname(stripped, &format!("{insert}.subsampled"));
    }
    if base.contains("{index}") {
        return Ok(base.replace("{index}", insert));
    }
    if base == crate::compression::STDOUT_PATH {
        return Err(NgError::script(
            "Paired-end reads cannot be written to STDOUT as a single FastQ stream (as `ngless -p` \
             does when the last value of the script is a read set). Either write them as \
             interleaved FastQ, with `write(reads, ofile=STDOUT, format_flags={interleaved})`, or \
             write them to a file: `write(reads, ofile='output.fq')` writes output.pair.1.fq, \
             output.pair.2.fq and output.singles.fq.",
        ));
    }
    for fq in [".fq", ".fastq"] {
        for compression in ["", ".gz", ".bz2", ".xz", ".zst", ".zstd"] {
            let ext = format!("{fq}{compression}");
            if let Some(stripped) = base.strip_suffix(&ext) {
                return Ok(format!("{stripped}.{insert}{ext}"));
            }
        }
    }
    Err(NgError::script(format!(
        "Cannot write paired-end reads to '{base}': the file name must end in .fq or .fastq \
         (optionally followed by a compression extension: .gz, .bz2, .xz, .zst), as the mates \
         are written to separate files (for example, output.fq.gz is written as \
         output.pair.1.fq.gz, output.pair.2.fq.gz and output.singles.fq.gz)."
    )))
}

/// Run the 2-3 independent output jobs of a paired write (`pair.1` / `pair.2` / `singles`). Each
/// job reads distinct inputs and writes its own output atomically, so the jobs share no state and
/// each output file is byte-identical regardless of the order they run in. Under `--jobs N`
/// (`N > 1`) they run concurrently — one thread per job — to overlap the CPU-bound recompression;
/// with a single thread this degrades to a serial loop, keeping the default path unchanged.
///
/// All handles are joined before returning; on failure the lowest-indexed job's error is returned
/// so the reported error is deterministic regardless of completion order.
fn write_fq_files_parallel(
    jobs: &[(Vec<&FastQFilePath>, String)],
    can_move: bool,
    temp_files: &crate::tempfiles::TempFiles,
) -> NgResult<()> {
    if crate::parallel::n_threads() <= 1 || jobs.len() < 2 {
        for (files, oname) in jobs {
            write_fq_files(files, oname, can_move, temp_files)?;
        }
        return Ok(());
    }
    std::thread::scope(|s| {
        let handles: Vec<_> = jobs
            .iter()
            .map(|(files, oname)| {
                s.spawn(move || write_fq_files(files, oname, can_move, temp_files))
            })
            .collect();
        let mut first_err = None;
        for h in handles {
            if let Err(e) = h.join().expect("write_fq_files worker panicked") {
                first_err.get_or_insert(e);
            }
        }
        first_err.map_or(Ok(()), Err)
    })
}

/// Write a list of FASTQ files to a single output (mirrors `moveOrCopyCompressFQs`): one file
/// is copied/recompressed, several are concatenated (decompressed) then compressed to `ofile`,
/// and an empty list produces an empty output file.
fn write_fq_files(
    files: &[&FastQFilePath],
    ofile: &str,
    can_move: bool,
    temp_files: &crate::tempfiles::TempFiles,
) -> NgResult<()> {
    use crate::compression::write_bytes;
    match files {
        [] => write_bytes(ofile, b""),
        // Single file keeps the verbatim `std::fs::copy` byte-copy fast path (load-bearing for
        // write byte-identity of un-preprocessed sets), or moves the temp file when allowed.
        [single] => move_or_copy_compress(&single.path, ofile, can_move, temp_files),
        // Stream each decompressed input through one compressing writer (bounded memory).
        many => {
            let paths: Vec<&Path> = many.iter().map(|f| f.path.as_path()).collect();
            stream_recompress(&paths, ofile)
        }
    }
}

/// Decompress each of `srcs` in turn and stream the concatenation through a single writer that
/// compresses per `ofile`'s extension. Memory use is bounded regardless of input size. Written
/// atomically (temp sibling + rename) so a partial output is never visible at `ofile`.
fn stream_recompress(srcs: &[&Path], ofile: &str) -> NgResult<()> {
    use crate::compression::{open_read, StreamWriter};
    crate::compression::write_atomically(ofile, |target| {
        let mut w = StreamWriter::create_at(target, ofile)?;
        for src in srcs {
            std::io::copy(&mut open_read(&src.to_string_lossy())?, &mut w).map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not write {ofile}: {e}"),
                )
            })?;
        }
        w.finish()
    })
}

/// Move or copy `src` to `ofile` (mirrors `moveOrCopyCompress` + `moveIfAllowed`). When `can_move`
/// is set, the source shares the destination's compression format, the destination is not STDOUT,
/// and the source is a temp file this run created (`ngleTemporaryFilesCreated`), the file is renamed
/// (with a cross-device copy fallback via [`copy_fastq`]) instead of copied. Otherwise it falls back
/// to a verbatim copy or a recompress.
fn move_or_copy_compress(
    src: &Path,
    ofile: &str,
    can_move: bool,
    temp_files: &crate::tempfiles::TempFiles,
) -> NgResult<()> {
    use crate::compression::detect;
    let src_str = src.to_string_lossy();
    if can_move
        && ofile != "/dev/stdout"
        && detect(&src_str) == detect(ofile)
        && temp_files.was_created(src)
    {
        // `moveOrCopy`: rename, falling back to a copy when the rename fails (e.g. a cross-device
        // EXDEV when the temp dir and output are on different filesystems).
        if std::fs::rename(src, ofile).is_ok() {
            return Ok(());
        }
    }
    copy_fastq(src, ofile)
}

/// Copy a FASTQ file to `ofile` (mirrors `moveOrCopyCompress`). When the source and
/// destination share a compression format the bytes are copied verbatim; otherwise the source
/// is decompressed and re-compressed to the destination format.
fn copy_fastq(src: &Path, ofile: &str) -> NgResult<()> {
    use crate::compression::detect;
    let src_str = src.to_string_lossy();
    if detect(&src_str) == detect(ofile) {
        // Copy to a temp sibling then rename, so a partial copy is never visible at `ofile`.
        crate::compression::write_atomically(ofile, |target| {
            let err = |e: std::io::Error| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!("Could not write {ofile}: {e}"),
                )
            };
            // Not `std::fs::copy`, which would truncate a file that STDOUT is redirected to.
            let mut input = std::fs::File::open(src).map_err(err)?;
            let mut output = crate::compression::create_file(target).map_err(err)?;
            std::io::copy(&mut input, &mut output)
                .map(|_| ())
                .map_err(err)
        })?;
    } else {
        stream_recompress(&[src], ofile)?;
    }
    Ok(())
}

/// Current local time formatted as Haskell's `formatTime defaultTimeLocale "%a %d-%m-%Y %R"`,
/// e.g. `Thu 02-07-2026 14:30` — the body of the `auto_comments=[{date}]` comment line. Because it
/// reads the wall clock it is inherently non-deterministic, so it is *not* exercised by the
/// byte-parity suite (the format string is the parity contract).
const WDAY_ABBR: [&str; 7] = ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"];

#[cfg(unix)]
fn script_run_date() -> String {
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs() as libc::time_t)
        .unwrap_or(0);
    let mut tm: libc::tm = unsafe { std::mem::zeroed() };
    // `localtime_r` applies the local timezone, matching Haskell's `getZonedTime`.
    if unsafe { libc::localtime_r(&now, &mut tm) }.is_null() {
        return String::new();
    }
    format!(
        "{} {:02}-{:02}-{:04} {:02}:{:02}",
        WDAY_ABBR[(tm.tm_wday as usize) % 7],
        tm.tm_mday,
        tm.tm_mon + 1,
        tm.tm_year + 1900,
        tm.tm_hour,
        tm.tm_min
    )
}

#[cfg(not(unix))]
fn script_run_date() -> String {
    // No libc on non-Unix targets: fall back to UTC (no local-timezone shift). NGLess targets Unix,
    // so this branch is a best-effort placeholder. Civil-from-days is Howard Hinnant's algorithm.
    let secs = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0);
    let days = secs.div_euclid(86_400);
    let rem = secs.rem_euclid(86_400);
    let (hour, min) = (rem / 3600, (rem % 3600) / 60);
    let wday = (days.rem_euclid(7) + 4) % 7; // 1970-01-01 was a Thursday (wday 4)
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = yoe + era * 400 + if m <= 2 { 1 } else { 0 };
    format!(
        "{} {:02}-{:02}-{:04} {:02}:{:02}",
        WDAY_ABBR[wday as usize], d, m, y, hour, min
    )
}

/// Build the comment lines for `write()` (mirrors `buildComment`): the manual `comment` (if
/// any) first, then each requested auto-comment block in order. The `# ` marker is *not*
/// included here (the caller prepends it, as `commentC "# "` does).
fn build_comment(
    comment: Option<&str>,
    auto: &[String],
    script_text: &str,
    hash: Option<&str>,
) -> NgResult<Vec<String>> {
    let mut out = Vec::new();
    if let Some(c) = comment {
        out.push(c.to_string());
    }
    for a in auto {
        match a.as_str() {
            // `Script run on <local time>` — mirrors `buildAutoComment AutoDate`.
            "date" => out.push(format!("Script run on {}", script_run_date())),
            // `map addInitialIndent . T.lines . ngleScriptText`, preceded by a header line.
            "script" => {
                out.push("Output generated by:".to_string());
                for line in script_text.lines() {
                    out.push(format!("    {line}"));
                }
            }
            // `Output hash: <md5>` — the hash injected as the hidden `__hash` argument by the
            // `add_output_hash` transform.
            "hash" => {
                let h = hash.ok_or_else(|| {
                    NgError::should_not_occur(
                        "auto_comments={hash} but no __hash argument was injected",
                    )
                })?;
                out.push(format!("Output hash: {h}"));
            }
            other => {
                return Err(NgError::script(format!(
                    "write: auto_comments={{{other}}} is not supported in this build yet."
                )))
            }
        }
    }
    Ok(out)
}

/// Write a counts TSV to `ofile` (mirrors the `NGOCounts` arm of `executeWrite`). Supports
/// `format={tsv|csv}`, a manual `comment=`, and `auto_comments=[{script}]` (each comment line
/// prefixed `# `).
fn write_counts(
    path: &Path,
    ofile: &str,
    args: &[(String, NGLessObject)],
    script_text: &str,
    can_move: bool,
    temp_files: &crate::tempfiles::TempFiles,
) -> NgResult<()> {
    let format = match lookup_arg(args, "format") {
        None => "tsv".to_string(),
        Some(NGLessObject::Symbol(s)) => s.clone(),
        Some(other) => {
            return Err(NgError::script(format!(
                "write: `format` should be a symbol, got {other:?}"
            )))
        }
    };
    let comment = match lookup_arg(args, "comment") {
        Some(NGLessObject::String(s)) => Some(s.clone()),
        _ => None,
    };
    let auto_comments: Vec<String> = match lookup_arg(args, "auto_comments") {
        Some(NGLessObject::List(items)) => items
            .iter()
            .map(|i| match i {
                NGLessObject::Symbol(s) => Ok(s.clone()),
                other => Err(NgError::script(format!(
                    "write: auto_comments must be a list of symbols, got {other:?}"
                ))),
            })
            .collect::<NgResult<Vec<String>>>()?,
        None => Vec::new(),
        Some(other) => {
            return Err(NgError::script(format!(
                "write: auto_comments must be a list of symbols, got {other:?}"
            )))
        }
    };
    let hash = match lookup_arg(args, "__hash") {
        Some(NGLessObject::String(s)) => Some(s.clone()),
        _ => None,
    };
    let comments = build_comment(
        comment.as_deref(),
        &auto_comments,
        script_text,
        hash.as_deref(),
    )?;
    // Fast path: an unmodified TSV with no comments is copied (and recompressed) verbatim, or moved
    // when allowed.
    if format == "tsv" && comments.is_empty() {
        return move_or_copy_compress(path, ofile, can_move, temp_files);
    }
    let body = crate::compression::read_to_string(&path.to_string_lossy())?;
    let mut out = String::new();
    for c in &comments {
        out.push_str("# ");
        out.push_str(c);
        out.push('\n');
    }
    match format.as_str() {
        "tsv" => out.push_str(&body),
        "csv" => out.push_str(&body.replace('\t', ",")),
        f => {
            return Err(NgError::script(format!(
                "Invalid format in write: {{{f}}}.\n\tWhen writing counts, only accepted values are {{tsv}} (TAB separated values; default) or {{csv}} (COMMA separated values)."
            )))
        }
    }
    crate::compression::write_bytes(ofile, out.as_bytes())
}

fn execute_print(v: &NGLessObject) -> NgResult<NGLessObject> {
    let s = match v {
        NGLessObject::String(s) => s.clone(),
        NGLessObject::Integer(i) => i.to_string(),
        NGLessObject::Double(d) => show_double(*d),
        other => return Err(NgError::script(format!("Cannot print {other:?}"))),
    };
    let stdout = std::io::stdout();
    let mut h = stdout.lock();
    h.write_all(s.as_bytes())
        .map_err(|e| NgError::new(NgErrorType::SystemError, e.to_string()))?;
    Ok(NGLessObject::Void)
}

/// `readlines(fname)`: read a file and return its lines as a list of strings (mirrors
/// `executeReadlines`). Lines are split on `\n`, a trailing `\r` is stripped (Windows line
/// endings), and no trailing empty line is produced when the file ends with a newline — exactly
/// what `linesC` does and what Rust's `str::lines()` provides.
fn execute_readlines(v: &NGLessObject) -> NgResult<NGLessObject> {
    let fname = match v {
        NGLessObject::String(s) => s,
        other => {
            return Err(NgError::should_not_occur(format!(
                "executeReadlines called with argument: {other:?}"
            )))
        }
    };
    let content = std::fs::read_to_string(fname).map_err(|e| {
        NgError::new(
            NgErrorType::DataError,
            format!("Could not read file '{fname}': {e}"),
        )
    })?;
    Ok(NGLessObject::List(
        content
            .lines()
            .map(|l| NGLessObject::String(l.to_string()))
            .collect(),
    ))
}

fn execute_read_int(v: &NGLessObject, args: &[(String, NGLessObject)]) -> NgResult<NGLessObject> {
    match v {
        NGLessObject::String(s) if s.is_empty() => match lookup_arg(args, "on_empty_return") {
            Some(NGLessObject::Integer(i)) => Ok(NGLessObject::Integer(*i)),
            _ => Err(NgError::script(
                "read_int: argument `on_empty_return` (an integer) is required for empty input",
            )),
        },
        NGLessObject::String(s) => {
            s.trim()
                .parse::<i64>()
                .map(NGLessObject::Integer)
                .map_err(|e| {
                    NgError::new(
                        NgErrorType::DataError,
                        format!("Could not parse integer from '{s}'. Error: {e}"),
                    )
                })
        }
        other => Err(NgError::script(format!(
            "Cannot parse this object as integer: {other:?}"
        ))),
    }
}

fn execute_read_double(
    v: &NGLessObject,
    args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    match v {
        NGLessObject::String(s) if s.is_empty() => match lookup_arg(args, "on_empty_return") {
            Some(NGLessObject::Double(d)) => Ok(NGLessObject::Double(*d)),
            Some(NGLessObject::Integer(i)) => Ok(NGLessObject::Double(*i as f64)),
            _ => Err(NgError::script(
                "read_double: argument `on_empty_return` (a double) is required for empty input",
            )),
        },
        NGLessObject::String(s) => s
            .trim()
            .parse::<f64>()
            .map(NGLessObject::Double)
            .map_err(|e| {
                NgError::new(
                    NgErrorType::DataError,
                    format!("Could not parse double from '{s}'. Error: {e}"),
                )
            }),
        other => Err(NgError::script(format!(
            "Cannot parse this object as double: {other:?}"
        ))),
    }
}

fn execute_method(
    met: &MethodName,
    self_v: &NGLessObject,
    _arg: Option<&NGLessObject>,
    _args: &[(String, NGLessObject)],
) -> NgResult<NGLessObject> {
    match (met.0.as_str(), self_v) {
        // NGOMappedRead methods (mirrors `executeMappedReadMethod`).
        ("flag", NGLessObject::MappedRead(samlines)) => {
            let flag = match _arg {
                Some(NGLessObject::Symbol(s)) => s.as_str(),
                _ => return Err(NgError::script("flag method requires a symbol argument")),
            };
            let v = match flag {
                "mapped" => samlines.iter().any(|s| s.is_aligned()),
                "unmapped" => !samlines.iter().any(|s| s.is_aligned()),
                other => {
                    return Err(NgError::script(format!(
                        "Flag {other:?} is unknown for method flag"
                    )))
                }
            };
            Ok(NGLessObject::Bool(v))
        }
        ("filter", NGLessObject::MappedRead(samlines)) => {
            let min_id_pc = lookup_int(_args, "min_identity_pc", -1)?;
            let min_match_size = lookup_int(_args, "min_match_size", -1)?;
            let max_trim = lookup_int(_args, "max_trim", -1)?;
            let reverse = lookup_bool(_args, "reverse", false)?;
            let use_newer = lookup_bool(_args, "__version11_or_higher", false)?;
            let action = match lookup_symbol(_args, "action", "drop")?.as_str() {
                "drop" => FilterAction::Drop,
                "unmatch" => FilterAction::Unmatch,
                other => {
                    return Err(NgError::script(format!(
                        "unknown action in filter(): `{other}`.\nAllowed values are:\n\tdrop\n\tunmatch\n\tkeep\n"
                    )))
                }
            };
            let opts = FilterOptions {
                min_id: min_id_pc as f64 / 100.0,
                min_match_size,
                max_trim,
                reverse,
                action,
                use_newer,
            };
            Ok(NGLessObject::MappedRead(select::apply_filter(
                &opts,
                samlines.clone(),
            )?))
        }
        ("some_match", NGLessObject::MappedRead(samlines)) => {
            let target = match _arg {
                Some(NGLessObject::String(s)) => s.as_str(),
                _ => {
                    return Err(NgError::script(
                        "some_match method requires a string argument",
                    ))
                }
            };
            Ok(NGLessObject::Bool(
                samlines.iter().any(|s| s.rname == target),
            ))
        }
        ("pe_filter", NGLessObject::MappedRead(samlines)) => Ok(NGLessObject::MappedRead(
            select::filter_pe(samlines.clone()),
        )),
        ("unique", NGLessObject::MappedRead(samlines)) => {
            Ok(NGLessObject::MappedRead(select::m_unique(samlines.clone())))
        }
        ("allbest", NGLessObject::MappedRead(samlines)) => {
            let use_newer = lookup_bool(_args, "__version11_or_higher", false)?;
            Ok(NGLessObject::MappedRead(select::m_besthit(
                use_newer,
                samlines.clone(),
            )))
        }
        ("name", NGLessObject::ReadSet { name, .. }) => Ok(NGLessObject::String(name.clone())),
        ("to_string", NGLessObject::Double(d)) => Ok(NGLessObject::String(show_double(*d))),
        ("to_string", NGLessObject::Integer(i)) => Ok(NGLessObject::String(i.to_string())),
        ("avg_quality", NGLessObject::Read(r)) => Ok(NGLessObject::Double(r.avg_quality())),
        ("n_to_zero_quality", NGLessObject::Read(r)) => {
            Ok(NGLessObject::Read(r.n_to_zero_quality()))
        }
        ("fraction_at_least", NGLessObject::Read(r)) => match _arg {
            Some(NGLessObject::Integer(minq)) => {
                Ok(NGLessObject::Double(r.fraction_at_least(*minq)))
            }
            _ => Err(NgError::script(
                "fraction_at_least requires an integer argument",
            )),
        },
        (other, _) => Err(NgError::script(format!(
            "Method `{other}` is not implemented in this build yet."
        ))),
    }
}

fn lookup_arg<'a>(args: &'a [(String, NGLessObject)], name: &str) -> Option<&'a NGLessObject> {
    args.iter().find(|(k, _)| k == name).map(|(_, v)| v)
}

fn lookup_bool(args: &[(String, NGLessObject)], name: &str, default: bool) -> NgResult<bool> {
    match lookup_arg(args, name) {
        None => Ok(default),
        Some(NGLessObject::Bool(b)) => Ok(*b),
        Some(other) => Err(NgError::script(format!(
            "Argument `{name}` should be a boolean, got {other:?}"
        ))),
    }
}

fn lookup_int(args: &[(String, NGLessObject)], name: &str, default: i64) -> NgResult<i64> {
    match lookup_arg(args, name) {
        None => Ok(default),
        Some(NGLessObject::Integer(i)) => Ok(*i),
        Some(other) => Err(NgError::script(format!(
            "Argument `{name}` should be an integer, got {other:?}"
        ))),
    }
}

fn lookup_symbol(args: &[(String, NGLessObject)], name: &str, default: &str) -> NgResult<String> {
    match lookup_arg(args, name) {
        None => Ok(default.to_string()),
        Some(NGLessObject::Symbol(s)) => Ok(s.clone()),
        Some(other) => Err(NgError::script(format!(
            "Argument `{name}` should be a symbol, got {other:?}"
        ))),
    }
}

/// Parse the `encoding` keyword argument shared by `fastq`/`paired` (and forwarded by the
/// directory/mocat loaders). Returns `None` for `auto` (autodetect from the data) and a forced
/// encoding otherwise (mirrors Haskell's `getEncArgument`). The type checker already restricts the
/// symbol to the accepted set, but the mapping is reproduced here for the runtime.
fn lookup_encoding(args: &[(String, NGLessObject)]) -> NgResult<Option<FastQEncoding>> {
    match lookup_symbol(args, "encoding", "auto")?.as_str() {
        "auto" => Ok(None),
        "33" | "sanger" => Ok(Some(FastQEncoding::Sanger)),
        "64" | "solexa" => Ok(Some(FastQEncoding::Solexa)),
        other => Err(NgError::script(format!(
            "Unknown encoding for fastq {other}"
        ))),
    }
}

/// Extract a list-of-symbols keyword argument (e.g. `keep_if=[{mapped}]`), defaulting to empty.
fn lookup_symbol_list(args: &[(String, NGLessObject)], name: &str) -> Vec<String> {
    match lookup_arg(args, name) {
        Some(NGLessObject::List(xs)) => xs
            .iter()
            .filter_map(|x| match x {
                NGLessObject::Symbol(s) => Some(s.clone()),
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// Extract a string or list-of-strings keyword argument; `None` when absent (mirrors the
/// `features`/`subfeatures` parsing in `parseOptions`).
fn lookup_string_list(
    args: &[(String, NGLessObject)],
    name: &str,
) -> NgResult<Option<Vec<String>>> {
    match lookup_arg(args, name) {
        None => Ok(None),
        Some(NGLessObject::String(s)) => Ok(Some(vec![s.clone()])),
        Some(NGLessObject::List(xs)) => {
            let mut out = Vec::with_capacity(xs.len());
            for x in xs {
                match x {
                    NGLessObject::String(s) => out.push(s.clone()),
                    other => {
                        return Err(NgError::script(format!(
                            "Argument `{name}` should be a list of strings, got element {other:?}"
                        )))
                    }
                }
            }
            Ok(Some(out))
        }
        Some(other) => Err(NgError::script(format!(
            "Argument `{name}` should be a string or list of strings, got {other:?}"
        ))),
    }
}

/// Look up an optional string/filename keyword argument.
fn lookup_opt_string(args: &[(String, NGLessObject)], name: &str) -> Option<String> {
    match lookup_arg(args, name) {
        Some(NGLessObject::String(s))
        | Some(NGLessObject::Filename(s))
        | Some(NGLessObject::SequenceSet(s)) => Some(s.clone()),
        _ => None,
    }
}

/// Parse an `@SQ` header line into `(sequence name, length)`; `None` for other headers or when
/// `SN:`/`LN:` are missing.
fn parse_sq_header(line: &str) -> Option<(String, i64)> {
    let mut fields = line.split('\t');
    if fields.next() != Some("@SQ") {
        return None;
    }
    let (mut name, mut len) = (None, None);
    for f in fields {
        if let Some(n) = f.strip_prefix("SN:") {
            name = Some(n.to_string());
        } else if let Some(l) = f.strip_prefix("LN:") {
            len = l.parse::<i64>().ok();
        }
    }
    Some((name?, len?))
}

/// The tag of a counts line: the bytes before the first TAB (mirrors `Interpretation.CountFile.tag`).
fn count_tag(line: &str) -> &str {
    match line.find('\t') {
        Some(i) => &line[..i],
        None => line,
    }
}

/// Whether every consecutive pair of lines is strictly tag-ordered (`checkCountFile`).
fn is_tag_ordered(text: &str) -> bool {
    let mut prev: Option<&str> = None;
    for line in text.lines() {
        if let Some(p) = prev {
            if count_tag(p) >= count_tag(line) {
                return false;
            }
        }
        prev = Some(line);
    }
    true
}

/// Reorder a counts file by tag (`normalizeCountFile`): keep leading comment/blank lines and the
/// following sample-name header line in place, then stable-sort the remaining rows by tag.
fn normalize_count_file(text: &str) -> String {
    let lines: Vec<&str> = text.lines().collect();
    let mut i = 0;
    let mut out: Vec<&str> = Vec::with_capacity(lines.len());
    while i < lines.len() && (lines[i].is_empty() || lines[i].starts_with('#')) {
        out.push(lines[i]);
        i += 1;
    }
    if i < lines.len() {
        out.push(lines[i]);
        i += 1;
    }
    let mut content: Vec<&str> = lines[i..].to_vec();
    content.sort_by(|a, b| count_tag(a).cmp(count_tag(b)));
    out.extend(content);
    let mut s = out.join("\n");
    s.push('\n');
    s
}

/// Build [`count::CountOpts`] from the keyword arguments (mirrors `parseOptions`).
fn parse_count_opts(
    args: &[(String, NGLessObject)],
    mapped_ref: Option<&str>,
    module_refs: &[crate::external_modules::ExternalReference],
) -> NgResult<crate::count::CountOpts> {
    use crate::count::{AnnotationMode, CountOpts, IntersectMode, MMMethod, NMode, StrandMode};

    let features =
        lookup_string_list(args, "features")?.unwrap_or_else(|| vec!["gene".to_string()]);
    let subfeatures = lookup_string_list(args, "subfeatures")?;

    let mm_method = match lookup_symbol(args, "multiple", "dist1")?.as_str() {
        "all1" => MMMethod::CountAll,
        "dist1" => MMMethod::Dist1,
        "1overN" => MMMethod::OneOverN,
        "unique_only" => MMMethod::UniqueOnly,
        other => {
            return Err(NgError::script(format!(
                "Unexpected value for `multiple`: {other}"
            )))
        }
    };

    let strand_mode = match lookup_symbol(args, "sense", "both")?.as_str() {
        "both" => StrandMode::Both,
        "sense" => StrandMode::Sense,
        "antisense" => StrandMode::Antisense,
        other => {
            return Err(NgError::script(format!(
                "Unexpected value for `sense`: {other}"
            )))
        }
    };

    let intersect_mode = match lookup_symbol(args, "mode", "union")?.as_str() {
        "union" => IntersectMode::Union,
        "intersection_strict" => IntersectMode::Strict,
        "intersection_non_empty" => IntersectMode::NonEmpty,
        other => {
            return Err(NgError::script(format!(
                "Unexpected value for `mode`: {other}"
            )))
        }
    };

    let norm_size = lookup_bool(args, "norm", false)?;
    let norm_default = if norm_size { "normed" } else { "raw" };
    let norm_mode = match lookup_symbol(args, "normalization", norm_default)?.as_str() {
        "raw" => NMode::Raw,
        "normed" => NMode::Normed,
        "scaled" => NMode::Scaled,
        "fpkm" => NMode::Fpkm,
        other => {
            return Err(NgError::script(format!(
                "Unexpected value for `normalization`: {other}"
            )))
        }
    };

    let min_count = if lookup_bool(args, "discard_zeros", false)? {
        f64::MIN_POSITIVE
    } else {
        lookup_int(args, "min", 0)? as f64
    };
    let include_minus1 = lookup_bool(args, "include_minus1", true)?;

    // Mirrors `parseAnnotationMode`: seqname wins, then an explicit `functional_map`, then an
    // explicit `gff_file`, then a `reference` — which defaults to the mapped read set's own reference
    // (`mappedref`) when not given. A packaged reference is resolved (downloading it if necessary) to
    // its bundled annotation file, choosing GFF or functional-map by which one the pack ships.
    let annotation_mode = if features == ["seqname"] {
        AnnotationMode::SeqName
    } else if let Some(m) = lookup_opt_string(args, "functional_map") {
        AnnotationMode::FunctionalMap(m)
    } else if let Some(g) = lookup_opt_string(args, "gff_file") {
        AnnotationMode::Gff(g)
    } else if let Some(refname) =
        lookup_opt_string(args, "reference").or_else(|| mapped_ref.map(str::to_string))
    {
        crate::output::info(0, &format!("Annotate with reference: {refname:?}"));
        let paths = crate::reference::ensure_data_present(&refname, module_refs)?;
        match (paths.gff_file, paths.functional_map) {
            (Some(g), None) => AnnotationMode::Gff(g),
            (None, Some(f)) => AnnotationMode::FunctionalMap(f),
            (None, None) => {
                return Err(NgError::script(format!(
                    "Could not find annotation file for '{refname}'"
                )))
            }
            (Some(_), Some(_)) => {
                return Err(NgError::new(
                    NgErrorType::DataError,
                    format!(
                        "Reference {refname} has both a GFF and a functional map file. Cannot figure out what to do."
                    ),
                ))
            }
        }
    } else {
        return Err(NgError::script(
            "For counting, you must use seqname mode, pass a `gff_file`, or pass a `functional_map`.".to_string(),
        ));
    };

    Ok(CountOpts {
        features,
        subfeatures,
        annotation_mode,
        intersect_mode,
        strand_mode,
        min_count,
        mm_method,
        norm_mode,
        include_minus1,
    })
}

/// Destructure a mapped read set value into its name and backing file path.
fn mapped_read_set(v: &NGLessObject, who: &str) -> NgResult<(String, PathBuf, Option<String>)> {
    match v {
        NGLessObject::MappedReadSet {
            name,
            path,
            reference,
        } => Ok((name.clone(), path.clone(), reference.clone())),
        other => Err(NgError::should_not_occur(format!(
            "{who} expected a mapped read set, got {other:?}"
        ))),
    }
}

fn as_string(v: &NGLessObject, who: &str) -> NgResult<String> {
    match v {
        NGLessObject::String(s) => Ok(s.clone()),
        NGLessObject::Filename(s) => Ok(s.clone()),
        other => Err(NgError::script(format!(
            "{who}: expected a string, got {other:?}"
        ))),
    }
}

fn type_label(v: &NGLessObject) -> &'static str {
    match v {
        NGLessObject::String(_) => "a string",
        NGLessObject::ReadSet { .. } => "a read set",
        _ => "this value",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sam::parse_sam_line;

    #[test]
    fn sanitize_entries_rejects_collisions() {
        let v = |xs: &[&str]| xs.iter().map(|x| x.to_string()).collect::<Vec<_>>();
        assert_eq!(
            sanitize_entries("lock1", &v(&["a/b", "c\\d", "e"])).unwrap(),
            v(&["a_b", "c_d", "e"])
        );
        for bad in [&["a/b", "a_b"][..], &["x", "a\\b", "a/b"], &["s", "s"]] {
            let err = sanitize_entries("run_for_all", &v(bad)).unwrap_err();
            assert_eq!(err.kind, NgErrorType::DataError);
        }
    }

    #[test]
    fn count_file_unordered_is_normalized() {
        let input = "# comment\n\tsample.fq\nB\t112\nA\t1\n-1\t5\n";
        assert!(!is_tag_ordered(input));
        assert_eq!(
            normalize_count_file(input),
            "# comment\n\tsample.fq\n-1\t5\nA\t1\nB\t112\n"
        );
    }

    #[test]
    fn count_file_already_ordered() {
        // No comments; header tag "" sorts before the rest, which are ascending.
        let input = "\tsample.fq\n-1\t5\nA\t1\nB\t2\n";
        assert!(is_tag_ordered(input));
    }

    #[test]
    fn build_comment_manual_then_script() {
        // `auto_comments=[{script}]` expands to a header line plus the script source, each
        // line indented by four spaces; a manual comment (if any) comes first.
        let script = "ngless '1.5'\n\ncount(x)\n";
        let cs = build_comment(Some("hello"), &["script".to_string()], script, None).unwrap();
        assert_eq!(
            cs,
            vec![
                "hello".to_string(),
                "Output generated by:".to_string(),
                "    ngless '1.5'".to_string(),
                "    ".to_string(),
                "    count(x)".to_string(),
            ]
        );
    }

    #[test]
    fn build_comment_unknown_auto_errors() {
        assert!(build_comment(None, &["bogus".to_string()], "", None).is_err());
    }

    #[test]
    fn build_comment_date_format() {
        // `auto_comments=[{date}]` yields one `Script run on <weekday DD-MM-YYYY HH:MM>` line.
        // The clock value is non-deterministic, so assert the shape, not the instant.
        let cs = build_comment(None, &["date".to_string()], "", None).unwrap();
        assert_eq!(cs.len(), 1);
        let line = &cs[0];
        assert!(line.starts_with("Script run on "), "got {line:?}");
        let body = line.trim_start_matches("Script run on ");
        // "Thu 02-07-2026 14:30"
        let parts: Vec<&str> = body.split(' ').collect();
        assert_eq!(parts.len(), 3, "got {line:?}");
        assert_eq!(parts[0].len(), 3, "weekday abbrev: {line:?}");
        assert_eq!(parts[1].len(), 10, "DD-MM-YYYY: {line:?}");
        assert_eq!(parts[2].len(), 5, "HH:MM: {line:?}");
        assert_eq!(parts[1].matches('-').count(), 2, "got {line:?}");
        assert_eq!(parts[2].matches(':').count(), 1, "got {line:?}");
    }
    use crate::parser::parse_ngless;

    fn s(v: &[&str]) -> Vec<String> {
        v.iter().map(|x| x.to_string()).collect()
    }

    #[test]
    fn split_path_matches_haskell() {
        // Mirrors `System.FilePath.splitPath` examples.
        assert_eq!(split_path("/a/b/c"), s(&["/", "a/", "b/", "c"]));
        assert_eq!(split_path("a/b/c"), s(&["a/", "b/", "c"]));
        assert_eq!(
            split_path("/directory/file.ext"),
            s(&["/", "directory/", "file.ext"])
        );
        assert_eq!(split_path(""), Vec::<String>::new());
    }

    #[test]
    fn is_sub_path_prefix_semantics() {
        // `base` components must be a prefix of `path` components. Mirrors `splitPath`, whose
        // intermediate components keep their trailing slash: a base *without* a trailing slash
        // (`/idx` → `["/", "idx"]`) does NOT match the slashed intermediate component (`"idx/"`),
        // so only the trailing-slash form matches — a faithful quirk of `isSubPath`.
        assert!(!is_sub_path("/idx/a/b", "/idx"));
        assert!(is_sub_path("/idx/a/b", "/idx/a/"));
        assert!(is_sub_path("/idx", "/idx"));
        // A longer base is never a sub-path; a relative path does not match an absolute base.
        assert!(!is_sub_path("/idx", "/idx/a"));
        assert!(!is_sub_path("/other/a", "/idx"));
        assert!(!is_sub_path("refdir/ref.fna", "/idx"));
        // An empty base is always a sub-path (mirrors `isSubPath' _ [] = True`).
        assert!(is_sub_path("/anything", ""));
    }

    #[test]
    fn match_up_pairs_with_singles() {
        // A paired sample with a singles file plus an unrelated single-end file.
        let files = s(&["a.pair.1.fq", "a.pair.2.fq", "a.single.fq", "b.fq"]);
        let (singletons, paired) = match_up(&files).unwrap();
        assert_eq!(singletons, s(&["b.fq"]));
        assert_eq!(
            paired,
            vec![(
                "a.pair.1.fq".to_string(),
                "a.pair.2.fq".to_string(),
                Some("a.single.fq".to_string())
            )]
        );
    }

    #[test]
    fn match_up_underscore_suffix_no_singles() {
        // `_1`/`_2` markers, gzip-compressed, with no matching singles file.
        let files = s(&["x_1.fq.gz", "x_2.fq.gz"]);
        let (singletons, paired) = match_up(&files).unwrap();
        assert!(singletons.is_empty());
        assert_eq!(
            paired,
            vec![("x_1.fq.gz".to_string(), "x_2.fq.gz".to_string(), None)]
        );
    }

    #[test]
    fn match_up_dedups_mate2() {
        // Seeing pair.2 before/after pair.1 must not produce a duplicate record.
        let files = s(&["a.pair.2.fq", "a.pair.1.fq"]);
        let (_, paired) = match_up(&files).unwrap();
        assert_eq!(paired.len(), 1);
    }

    // Mirrors Tests/LoadFQDirectory.hs `case_error_p1`/`case_error_p2`: a lone mate (pair.1 with no
    // pair.2, or vice-versa) is an error.
    #[test]
    fn match_up_unpaired_mate_is_error() {
        assert!(match_up(&s(&["sample/sample.pair.1.fq.bz2"])).is_err());
        assert!(match_up(&s(&["sample/sample.pair.2.fq.bz2"])).is_err());
    }

    // Mirrors Tests/LoadFQDirectory.hs `known_cases`: a single uncompressed/compressed read file
    // with no pairing markers is a singleton, not a pair.
    #[test]
    fn match_up_lone_files_are_singletons() {
        for f in [
            "sample/uncompressed.fq",
            "sample/sample.fq.gz",
            "sample/sample.fq.bz2",
        ] {
            let (singletons, paired) = match_up(&s(&[f])).unwrap();
            assert_eq!(singletons, s(&[f]));
            assert!(paired.is_empty());
        }
    }

    // Mirrors Tests/LoadFQDirectory.hs `known_cases`: bz2 pair.1/pair.2/single in a deeper
    // directory group into one paired record with a singles file.
    #[test]
    fn match_up_bz2_paired_with_single() {
        let files = s(&[
            "mocat_sample_bz2_paired/sample/sample.pair.1.fq.bz2",
            "mocat_sample_bz2_paired/sample/sample.pair.2.fq.bz2",
            "mocat_sample_bz2_paired/sample/sample.single.fq.bz2",
        ]);
        let (singletons, paired) = match_up(&files).unwrap();
        assert!(singletons.is_empty());
        assert_eq!(
            paired,
            vec![(
                "mocat_sample_bz2_paired/sample/sample.pair.1.fq.bz2".to_string(),
                "mocat_sample_bz2_paired/sample/sample.pair.2.fq.bz2".to_string(),
                Some("mocat_sample_bz2_paired/sample/sample.single.fq.bz2".to_string())
            )]
        );
    }

    // Mirrors Tests/LoadFQDirectory.hs `known_cases` "mixed": two paired samples (one with a
    // singles file, one without) plus an unrelated single-end file.
    #[test]
    fn match_up_mixed() {
        let files = s(&[
            "sample/sampleC.single.fq.bz2",
            "sample/sampleB.pair.1.fq.bz2",
            "sample/sampleB.pair.2.fq.bz2",
            "sample/sampleA.pair.1.fq.bz2",
            "sample/sampleA.pair.2.fq.bz2",
            "sample/sampleA.single.fq.bz2",
        ]);
        let (singletons, mut paired) = match_up(&files).unwrap();
        assert_eq!(singletons, s(&["sample/sampleC.single.fq.bz2"]));
        paired.sort();
        assert_eq!(
            paired,
            vec![
                (
                    "sample/sampleA.pair.1.fq.bz2".to_string(),
                    "sample/sampleA.pair.2.fq.bz2".to_string(),
                    Some("sample/sampleA.single.fq.bz2".to_string())
                ),
                (
                    "sample/sampleB.pair.1.fq.bz2".to_string(),
                    "sample/sampleB.pair.2.fq.bz2".to_string(),
                    None
                ),
            ]
        );
    }

    #[test]
    fn subsample_keeps_one_in_ten_records() {
        // 20 four-line records => 80 lines. drop90 keeps the first 4 of every 40 lines,
        // i.e. records 0 and 10 => 8 lines.
        let mut text = String::new();
        for i in 0..20 {
            text.push_str(&format!("@r{i}\nACGT\n+\nIIII\n"));
        }
        let out = subsample(text.as_bytes());
        let lines: Vec<&str> = out.lines().collect();
        assert_eq!(lines.len(), 8);
        assert_eq!(lines[0], "@r0");
        assert_eq!(lines[4], "@r10");
    }

    fn subsample(input: &[u8]) -> String {
        let mut out = Vec::new();
        subsample_stream(input, &mut out).unwrap();
        String::from_utf8(out).unwrap()
    }

    #[test]
    fn subsample_line_endings() {
        assert_eq!(subsample(b""), "");
        // A final line without a newline gets one; an empty line is a line.
        assert_eq!(subsample(b"@r0\nACGT\n+\nII"), "@r0\nACGT\n+\nII\n");
        assert_eq!(subsample(b"@r0\n\n"), "@r0\n\n");
        // `\r` is not a line terminator and is kept.
        assert_eq!(subsample(b"@r0\r\nA\r\n"), "@r0\r\nA\r\n");
    }

    #[test]
    fn subsample_stops_at_cap() {
        // 25,000 records are kept (100,000 lines); reading stops there, so the invalid bytes
        // after record 249,999 (the last one sampled is record 249,990) are never reached.
        struct Records(usize);
        impl std::io::Read for Records {
            fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
                if self.0 >= 250_000 {
                    return Err(std::io::Error::other("read past the cap"));
                }
                let rec = format!("@r{}\nACGT\n+\nIIII\n", self.0);
                self.0 += 1;
                buf[..rec.len()].copy_from_slice(rec.as_bytes());
                Ok(rec.len())
            }
        }
        let mut out = Vec::new();
        subsample_stream(std::io::BufReader::new(Records(0)), &mut out).unwrap();
        let out = String::from_utf8(out).unwrap();
        assert_eq!(out.lines().count(), 100_000);
        assert!(out.ends_with("@r249990\nACGT\n+\nIIII\n"));
    }

    fn run(text: &str) -> NgResult<()> {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let script = parse_ngless("test", true, text).expect("parse failed");
        // A private temp directory per run, so concurrently running tests cannot interfere
        // with each other's temporary files.
        let tmpdir = std::env::temp_dir().join(format!(
            "ngless_rust_run_{}_{}",
            std::process::id(),
            N.fetch_add(1, Ordering::Relaxed)
        ));
        let r = interpret(
            &script.body,
            &tmpdir,
            false,
            text,
            &[],
            &[],
            false,
            Vec::new(),
            Vec::new(),
            vec!["bwa".to_string()],
        )
        .map(|_| ());
        let _ = std::fs::remove_dir_all(&tmpdir);
        r
    }

    #[test]
    fn arithmetic_and_assert_pass() {
        // NGLess operators have no precedence and are right-associative, so the addition must
        // be parenthesised: `(40 + 2) == 42`, not `40 + 2 == 42`.
        run("ngless '1.5'\n__assert((40 + 2) == 42)\n__assert(1 < 2)\n__assert(not false)\n")
            .unwrap();
    }

    #[test]
    fn assert_failure_is_error() {
        assert!(run("ngless '1.5'\n__assert(1 > 2)\n").is_err());
    }

    #[test]
    fn variables_and_read_int() {
        run("ngless '1.5'\nx = read_int('7')\n__assert(x == 7)\n").unwrap();
    }

    #[test]
    fn read_int_on_empty_return() {
        run("ngless '1.5'\nx = read_int('', on_empty_return=3)\n__assert(x == 3)\n").unwrap();
    }

    #[test]
    fn list_indexing() {
        run("ngless '1.5'\nxs = [10, 20, 30]\n__assert(xs[1] == 20)\n__assert(len(xs) == 3)\n")
            .unwrap();
    }

    #[test]
    fn fastq_of_missing_file_errors() {
        // `fastq` of a non-existent file fails before mapping is ever reached.
        assert!(run("ngless '1.5'\nx = fastq('/nonexistent.fq')\ny = map(x)\n").is_err());
    }

    #[test]
    fn expand_path_no_placeholder_is_identity() {
        assert_eq!(expand_path_candidates("ref.fna", &[]), vec!["ref.fna"]);
        assert_eq!(
            expand_path_candidates("dir/ref.fna", &["ignored".to_string()]),
            vec!["dir/ref.fna"]
        );
    }

    #[test]
    fn expand_path_placeholder_joins_search_dirs() {
        let search = vec!["subdir1".to_string(), "subdir2".to_string()];
        assert_eq!(
            expand_path_candidates("<data>/ref.fna", &search),
            vec!["subdir1/ref.fna", "subdir2/ref.fna"]
        );
        // An empty placeholder `<>` works the same way.
        assert_eq!(
            expand_path_candidates("<>/ref.fna", &["d".to_string()]),
            vec!["d/ref.fna"]
        );
    }

    #[test]
    fn expand_path_named_search_entries() {
        // `name=/path` entries only match the matching placeholder name.
        let search = vec!["data=/opt/refs".to_string(), "other=/elsewhere".to_string()];
        assert_eq!(
            expand_path_candidates("<data>/ref.fna", &search),
            vec!["/opt/refs/ref.fna"]
        );
        // A plain entry always matches.
        assert_eq!(
            expand_path_candidates("<data>/ref.fna", &["/plain".to_string()]),
            vec!["/plain/ref.fna"]
        );
    }

    #[test]
    fn parse_fasta_counts_sequence_bases() {
        let fa = ">seq1 desc\nACGT\nACGT\n>seq2\nTTTTTT\n";
        let seqs = parse_fasta(fa);
        assert_eq!(seqs.len(), 2);
        assert_eq!(seqs[0].length, 8);
        assert_eq!(seqs[0].record, ">seq1 desc\nACGT\nACGT\n");
        assert_eq!(seqs[1].length, 6);
    }

    /// Run [`merge_sam_files_to`] on the given SAM texts (in a fresh temp dir) and return the
    /// merged output and the number of files left in the temp dir.
    fn merge_sams(inputs: &[&str]) -> (NgResult<String>, usize) {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let dir = std::env::temp_dir().join(format!(
            "ngless-merge-test-{}-{}",
            std::process::id(),
            N.fetch_add(1, Ordering::Relaxed)
        ));
        let temp = crate::tempfiles::TempFiles::new(&dir, false);
        let paths: Vec<PathBuf> = inputs
            .iter()
            .map(|text| {
                let p = temp.new_file("in.", "sam").unwrap();
                std::fs::write(&p, text).unwrap();
                p
            })
            .collect();
        let out = temp.new_file("out.", "sam").unwrap();
        let r = merge_sam_files_to(&paths, &out, &temp)
            .map(|()| std::fs::read_to_string(&out).unwrap());
        let n_files = std::fs::read_dir(&dir).unwrap().count();
        drop(temp);
        let _ = std::fs::remove_dir_all(&dir);
        (r, n_files - inputs.len() - 1)
    }

    const MERGE_A: &str = "@HD\tVN:1.0\n@SQ\tSN:a\tLN:100\n\
        r1\t0\ta\t1\t60\t10M\t*\t0\t0\tACGTACGTAC\tIIIIIIIIII\tNM:i:2\n\
        r2\t4\t*\t0\t0\t*\t*\t0\t0\tACGT\tIIII\n";
    const MERGE_B: &str = "@SQ\tSN:b\tLN:100\n\
        r1\t0\tb\t5\t60\t10M\t*\t0\t0\tACGTACGTAC\tIIIIIIIIII\tNM:i:0\n\
        r2\t0\tb\t1\t60\t4M\t*\t0\t0\tACGT\tIIII\tNM:i:0\n";

    #[test]
    fn merge_sam_files_keeps_best_per_read() {
        let (out, left) = merge_sams(&[MERGE_A, MERGE_B]);
        let out = out.unwrap();
        let lines: Vec<&str> = out.lines().collect();
        assert_eq!(lines.len(), 5);
        assert_eq!(
            &lines[..3],
            ["@HD\tVN:1.0", "@SQ\tSN:a\tLN:100", "@SQ\tSN:b\tLN:100"]
        );
        // r1: fewer mismatches in b; r2: aligned (b) beats unaligned (a).
        assert!(lines[3].starts_with("r1\t0\tb\t5\t"), "{}", lines[3]);
        assert!(lines[4].starts_with("r2\t0\tb\t1\t"), "{}", lines[4]);
        assert_eq!(left, 0);
    }

    #[test]
    fn merge_sam_files_moves_late_headers_first() {
        let late_a = MERGE_A.replace("\nr2\t", "\n@CO\tlate\nr2\t");
        let (out, left) = merge_sams(&[&late_a, MERGE_B]);
        let (expected, _) = merge_sams(&[MERGE_A, MERGE_B]);
        let expected = expected
            .unwrap()
            .replacen("@SQ\tSN:b", "@CO\tlate\n@SQ\tSN:b", 1);
        assert_eq!(out.unwrap(), expected);
        assert_eq!(left, 0);
    }

    #[test]
    fn merge_sam_files_rejects_unsynced_inputs() {
        let longer = format!("{MERGE_B}r3\t4\t*\t0\t0\t*\t*\t0\t0\tACGT\tIIII\n");
        assert!(merge_sams(&[MERGE_A, &longer]).0.is_err());
        assert!(merge_sams(&[&longer, MERGE_A]).0.is_err());
        // No inputs: an empty output.
        assert_eq!(merge_sams(&[]).0.unwrap(), "");
    }

    #[test]
    fn pick_best_keeps_maximal_match() {
        // Two alignments of the same mate: a 50-base perfect match beats a 30-base one.
        let good = parse_sam_line("r\t0\tg1\t1\t60\t50M\t*\t0\t0\tACGT\tIIII\tNM:i:0").unwrap();
        let worse = parse_sam_line("r\t0\tg2\t1\t60\t30M20S\t*\t0\t0\tACGT\tIIII\tNM:i:0").unwrap();
        let merged = merge_sam_group(&[good.clone(), worse]).unwrap();
        assert_eq!(merged.len(), 1);
        assert_eq!(merged[0].rname, "g1");
    }

    #[test]
    fn pick_best_unaligned_passes_one_through() {
        let una = parse_sam_line("r\t4\t*\t0\t0\t*\t*\t0\t0\tACGT\tIIII\tNM:i:0").unwrap();
        let merged = merge_sam_group(&[una.clone(), una]).unwrap();
        assert_eq!(merged.len(), 1);
    }

    // --- FASTQ path (file-backed) -------------------------------------------

    /// A unique temp path tagged by the caller, so parallel tests never collide.
    fn unique_temp(tag: &str, ext: &str) -> std::path::PathBuf {
        use std::sync::atomic::{AtomicU64, Ordering};
        static N: AtomicU64 = AtomicU64::new(0);
        let n = N.fetch_add(1, Ordering::Relaxed);
        std::env::temp_dir().join(format!(
            "ngless_rust_{tag}_{}_{n}.{ext}",
            std::process::id()
        ))
    }

    fn write_temp_fastq(tag: &str) -> std::path::PathBuf {
        // Three reads; qualities chosen (Sanger) so substrim(min_quality=20) and the length
        // filter give predictable results.
        let p = unique_temp(tag, "fq");
        // 'I' = qual 40, '#' = qual 2 (Sanger offset 33)
        let content = "\
@r1\nACGTACGT\n+\nIIIIIIII\n\
@r2\nAAAATTTT\n+\nIIII####\n\
@r3\nGGGGCCCC\n+\n########\n";
        std::fs::write(&p, content).unwrap();
        p
    }

    #[test]
    fn fastq_preprocess_write_end_to_end() {
        let input = write_temp_fastq("ppin");
        let output = unique_temp("ppout", "fq");
        let script = format!(
            "ngless '1.5'\n\
             input = fastq('{}')\n\
             input = preprocess(input) using |read|:\n\
             \x20\x20\x20\x20read = substrim(read, min_quality=20)\n\
             \x20\x20\x20\x20if len(read) < 4:\n\
             \x20\x20\x20\x20\x20\x20\x20\x20discard\n\
             write(input, ofile='{}')\n",
            input.display(),
            output.display()
        );
        run(&script).unwrap();
        let out = std::fs::read_to_string(&output).unwrap();
        // r1 is all high quality -> kept (length 8). r2 keeps only "AAAA" (length 4) -> kept.
        // r3 is all low quality -> trimmed to length 0 -> discarded by the length filter.
        assert!(out.contains("@r1"));
        assert!(out.contains("@r2\nAAAA\n"));
        assert!(!out.contains("@r3"));
        let _ = std::fs::remove_file(&input);
        let _ = std::fs::remove_file(&output);
    }

    #[test]
    fn read_slicing_in_block() {
        let input = write_temp_fastq("slicein");
        let output = unique_temp("sliceout", "fq");
        let script = format!(
            "ngless '1.5'\n\
             input = fastq('{}')\n\
             input = preprocess(input) using |read|:\n\
             \x20\x20\x20\x20read = read[2:]\n\
             write(input, ofile='{}')\n",
            input.display(),
            output.display()
        );
        run(&script).unwrap();
        let out = std::fs::read_to_string(&output).unwrap();
        // r1 ACGTACGT sliced from index 2 -> GTACGT
        assert!(out.contains("@r1\nGTACGT\n"));
        let _ = std::fs::remove_file(&input);
        let _ = std::fs::remove_file(&output);
    }

    #[test]
    fn format_fq_oname_cases() {
        assert_eq!(
            format_fq_oname("output.fq", "pair.1").unwrap(),
            "output.pair.1.fq"
        );
        assert_eq!(
            format_fq_oname("o.fq.gz", "singles").unwrap(),
            "o.singles.fq.gz"
        );
        assert_eq!(
            format_fq_oname("x{index}y.fq", "pair.2").unwrap(),
            "xpair.2y.fq"
        );
        assert!(format_fq_oname("output.sam", "pair.1").is_err());
        assert_eq!(
            format_fq_oname("o.fastq.zst", "pair.1").unwrap(),
            "o.pair.1.fastq.zst"
        );
        assert_eq!(
            format_fq_oname("o.fq.xz", "pair.2").unwrap(),
            "o.pair.2.fq.xz"
        );
        let e = format_fq_oname("/dev/stdout", "pair.1").unwrap_err();
        assert!(e.message.contains("{interleaved}"));
    }

    #[test]
    fn paired_preprocess_write_end_to_end() {
        // Each mate has two reads: r1 stays long enough to survive, r2 is trimmed away in both
        // mates -> the pair is dropped entirely, leaving no singletons.
        let content = "\
@p1\nACGTACGTAC\n+\nIIIIIIIIII\n\
@p2\nAC\n+\nII\n";
        let m1 = unique_temp("m1", "fq");
        let m2 = unique_temp("m2", "fq");
        std::fs::write(&m1, content).unwrap();
        std::fs::write(&m2, content).unwrap();
        let base = unique_temp("pout", "fq");
        let script = format!(
            "ngless '1.5'\n\
             input = paired('{}', '{}')\n\
             input = preprocess(input) using |read|:\n\
             \x20\x20\x20\x20if len(read) < 5:\n\
             \x20\x20\x20\x20\x20\x20\x20\x20discard\n\
             write(input, ofile='{}')\n",
            m1.display(),
            m2.display(),
            base.display()
        );
        run(&script).unwrap();
        let base_s = base.to_string_lossy().to_string();
        let o1 = format_fq_oname(&base_s, "pair.1").unwrap();
        let o2 = format_fq_oname(&base_s, "pair.2").unwrap();
        let singles = format_fq_oname(&base_s, "singles").unwrap();
        let out1 = std::fs::read_to_string(&o1).unwrap();
        let out2 = std::fs::read_to_string(&o2).unwrap();
        assert_eq!(out1, "@p1\nACGTACGTAC\n+\nIIIIIIIIII\n");
        assert_eq!(out2, "@p1\nACGTACGTAC\n+\nIIIIIIIIII\n");
        // No singletons survived, so the singles file is never written.
        assert!(!std::path::Path::new(&singles).exists());
        for p in [&m1, &m2] {
            let _ = std::fs::remove_file(p);
        }
        let _ = std::fs::remove_file(&o1);
        let _ = std::fs::remove_file(&o2);
    }
}
