//! Runtime values and pure evaluation helpers, mirroring the relevant parts of
//! `NGLess/Language.hs` (`NGLessObject`, `evalBinary`) and `NGLess/Interpret.hs`
//! (`_evalUnary`, `_evalIndex`).
//!
//! Only the subset needed by the current interpreter is present: scalars, symbols, filenames,
//! void and lists. The sequence/mapping/counts values arrive with their subsystems in later
//! milestones.

use crate::ast::BOp;
use crate::errors::{NgError, NgResult};
use crate::fastq::{ReadSet, ShortRead};
use crate::sam::SamLine;
use std::cmp::Ordering;

#[derive(Clone, Debug, PartialEq)]
pub enum NGLessObject {
    String(String),
    Bool(bool),
    Integer(i64),
    Double(f64),
    Symbol(String),
    Filename(String),
    Void,
    List(Vec<NGLessObject>),
    Read(ShortRead),
    /// A file-backed read set (see [`ReadSet`]). `name` is the user-facing name (the original
    /// file path or a `group`/`paired` name); the data lives in the referenced files on disk.
    ReadSet {
        name: String,
        readset: ReadSet,
    },
    /// A FASTA sequence set backed by a file on disk (mirrors `NGOSequenceSet`), e.g. the contigs
    /// produced by `assemble`. `write` copies the file to the output.
    SequenceSet(String),
    /// A counts/statistics table backed by a TSV file on disk (mirrors `NGOCounts (File ...)`),
    /// e.g. the result of `qcstats`. `write` copies the file to the output.
    Counts(std::path::PathBuf),
    /// A mapped read set backed by a SAM/BAM file on disk (mirrors `NGOMappedReadSet`), e.g. the
    /// result of `samfile`. `name` is the user-facing group name. `reference` carries the packaged
    /// reference database name the reads were mapped against (the third field of Haskell's
    /// `NGOMappedReadSet`), and is `None` for reads mapped against a plain `fafile=` or produced by
    /// `samfile`/merge/external commands. `count()` uses it as the default `reference` argument when
    /// none is given explicitly.
    MappedReadSet {
        name: String,
        path: std::path::PathBuf,
        reference: Option<String>,
    },
    /// One group of SAM alignment records sharing a read name (mirrors `NGOMappedRead`). This is
    /// the value bound to the block variable of `select(...) using |mr|:`.
    MappedRead(Vec<SamLine>),
}

impl NGLessObject {
    /// The on-disk files backing this value (mirrors `extractFiles`/`extractFilesRS` in
    /// `Interpret.hs`). Scalars, symbols, reads and mapped-read groups carry no backing file and
    /// contribute nothing; file-backed values contribute their path(s); a list contributes the
    /// union of its elements'. Used by the mid-run temp-file GC to compute the set of files still
    /// referenced by live variables.
    pub fn backing_files(&self) -> Vec<std::path::PathBuf> {
        use std::path::PathBuf;
        match self {
            NGLessObject::String(_)
            | NGLessObject::Bool(_)
            | NGLessObject::Integer(_)
            | NGLessObject::Double(_)
            | NGLessObject::Symbol(_)
            | NGLessObject::Void
            | NGLessObject::Read(_)
            | NGLessObject::MappedRead(_) => Vec::new(),
            NGLessObject::Filename(f) | NGLessObject::SequenceSet(f) => vec![PathBuf::from(f)],
            NGLessObject::Counts(path) => vec![path.clone()],
            NGLessObject::MappedReadSet { path, .. } => vec![path.clone()],
            NGLessObject::ReadSet { readset, .. } => {
                let mut out = Vec::new();
                for (m1, m2) in &readset.pairs {
                    out.push(m1.path.clone());
                    out.push(m2.path.clone());
                }
                for s in &readset.singletons {
                    out.push(s.path.clone());
                }
                out
            }
            NGLessObject::List(items) => items.iter().flat_map(|o| o.backing_files()).collect(),
        }
    }

    fn type_name(&self) -> &'static str {
        match self {
            NGLessObject::String(_) => "string",
            NGLessObject::Bool(_) => "bool",
            NGLessObject::Integer(_) => "integer",
            NGLessObject::Double(_) => "double",
            NGLessObject::Symbol(_) => "symbol",
            NGLessObject::Filename(_) => "filename",
            NGLessObject::Void => "void",
            NGLessObject::List(_) => "list",
            NGLessObject::Read(_) => "read",
            NGLessObject::ReadSet { .. } => "readset",
            NGLessObject::SequenceSet(_) => "sequenceset",
            NGLessObject::Counts(_) => "counts",
            NGLessObject::MappedReadSet { .. } => "mappedreadset",
            NGLessObject::MappedRead(_) => "mappedread",
        }
    }
}

// Mirrors `Index` in `ast.rs` but with already-evaluated values. `IxOne` is for `[i]`, `IxTwo` for
// `[a:b]`.
pub enum IndexValue {
    One(NGLessObject),
    Two(Option<NGLessObject>, Option<NGLessObject>),
}

/// Format a double exactly the way Haskell's `show` does (`showFloat`/`formatRealFloat
/// FFGeneric`): a fixed-point layout for exponents in `0..=7`, scientific notation otherwise,
/// always with a fractional part (e.g. `1.0`, `36.0`, `3.896103896103896e-2`). The shortest
/// round-tripping digits come from Rust's `{:e}` formatting, which (like Haskell's
/// `floatToDigits`) yields the unique minimal digit sequence.
pub fn show_double(x: f64) -> String {
    if x.is_nan() {
        return "NaN".to_string();
    }
    if x.is_infinite() {
        return if x < 0.0 { "-Infinity" } else { "Infinity" }.to_string();
    }
    if x == 0.0 {
        return if x.is_sign_negative() { "-0.0" } else { "0.0" }.to_string();
    }
    if x < 0.0 {
        return format!("-{}", show_double(-x));
    }
    // `{:e}` gives `d[.ddd]e±X`, i.e. value = mantissa × 10^X with a single leading digit.
    let s = format!("{x:e}");
    let (mantissa, exp_str) = s.split_once('e').expect("{:e} always contains 'e'");
    let exp_x: i32 = exp_str.parse().expect("valid exponent");
    let ds: Vec<char> = mantissa.chars().filter(|c| *c != '.').collect();
    // floatToDigits exponent: value = 0.d1d2… × 10^e, so e = X + 1.
    let e = exp_x + 1;
    if !(0..=7).contains(&e) {
        // Scientific: d.rest e(e-1), with `.0` when there is no remaining digit.
        let d = ds[0];
        let rest: String = ds[1..].iter().collect();
        let rest = if rest.is_empty() {
            "0".to_string()
        } else {
            rest
        };
        format!("{d}.{rest}e{}", e - 1)
    } else if e <= 0 {
        let zeros = "0".repeat((-e) as usize);
        let digits: String = ds.iter().collect();
        format!("0.{zeros}{digits}")
    } else {
        let e = e as usize;
        let mut ds = ds;
        while ds.len() < e {
            ds.push('0');
        }
        let before: String = ds[..e].iter().collect();
        let after: String = ds[e..].iter().collect();
        let after = if after.is_empty() {
            "0".to_string()
        } else {
            after
        };
        format!("{before}.{after}")
    }
}

fn as_double(v: &NGLessObject) -> NgResult<f64> {
    match v {
        NGLessObject::Double(d) => Ok(*d),
        NGLessObject::Integer(i) => Ok(*i as f64),
        other => Err(NgError::script(format!(
            "Expected numeric value, got: {}",
            other.type_name()
        ))),
    }
}

/// Join two paths the way `System.FilePath.</>` does (a simplified version).
pub(crate) fn path_append(a: &str, b: &str) -> String {
    if b.starts_with('/') {
        b.to_string()
    } else if a.is_empty() || a.ends_with('/') {
        format!("{a}{b}")
    } else {
        format!("{a}/{b}")
    }
}

/// Evaluate a binary operator, mirroring `evalBinary` in Language.hs.
pub fn eval_binary(op: BOp, a: &NGLessObject, b: &NGLessObject) -> NgResult<NGLessObject> {
    use NGLessObject::*;
    match op {
        BOp::Add => match (a, b) {
            (Integer(x), Integer(y)) => int_arith(x.checked_add(*y), *x, "+", *y),
            (String(x), String(y)) => Ok(String(format!("{x}{y}"))),
            _ => Ok(Double(as_double(a)? + as_double(b)?)),
        },
        BOp::Sub => match (a, b) {
            (Integer(x), Integer(y)) => int_arith(x.checked_sub(*y), *x, "-", *y),
            _ => Ok(Double(as_double(a)? - as_double(b)?)),
        },
        BOp::Mul => match (a, b) {
            (Integer(x), Integer(y)) => int_arith(x.checked_mul(*y), *x, "*", *y),
            _ => Ok(Double(as_double(a)? * as_double(b)?)),
        },
        BOp::PathAppend => match (a, b) {
            (String(x), String(y)) => Ok(String(path_append(x, y))),
            _ => Err(NgError::script(
                "Operator </> must be applied to a pair of strings",
            )),
        },
        BOp::EQ | BOp::NEQ | BOp::LT | BOp::GT | BOp::LTE | BOp::GTE => {
            let ord = match (a, b) {
                (String(x), String(y)) if matches!(op, BOp::EQ | BOp::NEQ) => Some(x.cmp(y)),
                (Integer(x), Integer(y)) => Some(x.cmp(y)),
                (Integer(x), Double(y)) => cmp_int_double(*x, *y),
                (Double(x), Integer(y)) => cmp_int_double(*y, *x).map(Ordering::reverse),
                _ => as_double(a)?.partial_cmp(&as_double(b)?),
            };
            Ok(Bool(match ord {
                Some(o) => match op {
                    BOp::LT => o.is_lt(),
                    BOp::GT => o.is_gt(),
                    BOp::LTE => o.is_le(),
                    BOp::GTE => o.is_ge(),
                    BOp::EQ => o.is_eq(),
                    _ => o.is_ne(),
                },
                // NaN is unordered: every comparison except `!=` is false.
                None => op == BOp::NEQ,
            }))
        }
    }
}

/// The result of checked integer arithmetic: overflow is an error rather than wrapping (release
/// builds) or panicking (debug builds).
fn int_arith(r: Option<i64>, x: i64, op: &str, y: i64) -> NgResult<NGLessObject> {
    r.map(NGLessObject::Integer).ok_or_else(|| {
        NgError::script(format!(
            "Integer overflow: {x} {op} {y} does not fit in a 64-bit integer"
        ))
    })
}

/// Compare an integer with a double exactly (converting the integer to `f64` would round it once
/// it exceeds 2^53). `None` if `d` is NaN.
fn cmp_int_double(i: i64, d: f64) -> Option<Ordering> {
    if d.is_nan() {
        return None;
    }
    // 2^63 is exactly representable; every i64 is in [-2^63, 2^63).
    const TWO_63: f64 = 9_223_372_036_854_775_808.0;
    if d >= TWO_63 {
        return Some(Ordering::Less);
    }
    if d < -TWO_63 {
        return Some(Ordering::Greater);
    }
    let t = d.trunc();
    // `t` is integral and within i64 range, so the cast is exact.
    Some(
        i.cmp(&(t as i64))
            .then_with(|| 0.0.partial_cmp(&(d - t)).unwrap()),
    )
}

/// Evaluate a unary operator, mirroring `_evalUnary`.
pub fn eval_unary(op: crate::ast::UOp, v: &NGLessObject) -> NgResult<NGLessObject> {
    use crate::ast::UOp;
    use NGLessObject::*;
    match (op, v) {
        (UOp::Minus, Integer(n)) => n.checked_neg().map(Integer).ok_or_else(|| {
            NgError::script(format!(
                "Integer overflow: -({n}) does not fit in a 64-bit integer"
            ))
        }),
        (UOp::Minus, Double(n)) => Ok(Double(-n)),
        (UOp::Len, List(elems)) => Ok(Integer(elems.len() as i64)),
        (UOp::Len, Read(r)) => Ok(Integer(r.len() as i64)),
        (UOp::Not, Bool(b)) => Ok(Bool(!b)),
        _ => Err(NgError::script(format!(
            "invalid unary operation ({op:?}) on value of type {}",
            v.type_name()
        ))),
    }
}

/// Lists with at most this many elements are shown in full in index error messages; longer ones
/// show only their first [`LIST_HEAD`] and last [`LIST_TAIL`] elements.
const LIST_SHOW_ALL: usize = 10;
const LIST_HEAD: usize = 5;
const LIST_TAIL: usize = 3;
/// Longest rendering of a single list element in an error message (in characters).
const ELEMENT_MAX_CHARS: usize = 100;

/// A short, script-like rendering of a value for error messages (`'text'`, `3`, `[1, 2]`, ...).
/// File-backed and other opaque values are shown by their type only.
fn brief_show(v: &NGLessObject) -> String {
    let s = match v {
        NGLessObject::String(s) | NGLessObject::Filename(s) => format!("'{s}'"),
        NGLessObject::Integer(i) => i.to_string(),
        NGLessObject::Double(d) => show_double(*d),
        NGLessObject::Bool(b) => if *b { "True" } else { "False" }.to_string(),
        NGLessObject::Symbol(s) => format!("{{{s}}}"),
        NGLessObject::List(elems) => brief_show_list(elems),
        other => format!("<{}>", other.type_name()),
    };
    if s.chars().count() > ELEMENT_MAX_CHARS {
        let cut: String = s.chars().take(ELEMENT_MAX_CHARS - 3).collect();
        format!("{cut}...")
    } else {
        s
    }
}

/// Render a list for an error message: in full when short, otherwise abbreviated to its first and
/// last few elements (lists may hold thousands of elements, e.g. one per sample).
fn brief_show_list(elems: &[NGLessObject]) -> String {
    let parts: Vec<String> = if elems.len() <= LIST_SHOW_ALL {
        elems.iter().map(brief_show).collect()
    } else {
        let omitted = elems.len() - LIST_HEAD - LIST_TAIL;
        elems[..LIST_HEAD]
            .iter()
            .map(brief_show)
            .chain(std::iter::once(format!("... ({omitted} more) ...")))
            .chain(elems[elems.len() - LIST_TAIL..].iter().map(brief_show))
            .collect()
    };
    format!("[{}]", parts.join(", "))
}

/// The error message for an out-of-range `list[ix]` (shared by the early `__check_index_access`
/// check and by evaluation). `name` is the indexed variable (or `ARGV`), when the list is one.
/// `prefix` is put in front of the message (e.g. the line number).
pub fn index_error_message(
    prefix: &str,
    name: Option<&str>,
    ix: i64,
    elems: &[NGLessObject],
) -> String {
    let len = elems.len();
    let what = name.unwrap_or("list");
    let elements = if len == 1 { "element" } else { "elements" };
    let valid = match len {
        0 => "it is empty".to_string(),
        1 => "the only valid index is 0".to_string(),
        _ => format!("valid indices are 0 to {}", len - 1),
    };
    let mut msg = format!(
        "{prefix}Index {ix} is out of range for {what}, which has {len} {elements} ({valid})."
    );
    if len > 0 {
        msg.push_str(&format!("\n    {what} = {}", brief_show_list(elems)));
    }
    if name == Some("ARGV") {
        msg.push_str(
            "\nNote that ARGV[0] is the script name: the first command-line argument is ARGV[1].",
        );
        if ix >= len as i64 {
            let needed = ix as usize;
            let given = len.saturating_sub(1);
            msg.push_str(&format!(
                "\nThis script requires at least {needed} command-line argument{}, but {given} {} given.",
                if needed == 1 { "" } else { "s" },
                if given == 1 { "was" } else { "were" },
            ));
        }
    } else if ix == len as i64 {
        msg.push_str("\nPlease note that NGLess uses 0-based indexing.");
    } else if ix < 0 {
        msg.push_str("\nNegative indices are not supported.");
    }
    msg
}

/// The variable name of an indexed expression (`x` in `x[0]`, or `ARGV`), for error messages.
pub fn indexed_name(e: &crate::ast::Expression) -> Option<&str> {
    use crate::ast::{Expression, Variable};
    match e {
        Expression::Lookup(_, Variable(v)) | Expression::BuiltinConstant(Variable(v)) => {
            Some(v.as_str())
        }
        _ => None,
    }
}

/// Evaluate an index expression, mirroring `_evalIndex`. `indices` is the already-evaluated
/// index (one element for `[i]`, two for `[a:b]`). `name` is the indexed variable, if any (used
/// only in error messages).
pub fn eval_index(
    v: &NGLessObject,
    indices: &IndexValue,
    name: Option<&str>,
) -> NgResult<NGLessObject> {
    use NGLessObject::*;
    match (v, indices) {
        (List(elems), IndexValue::One(Integer(ix))) => {
            let ix = *ix;
            if ix < 0 || ix as usize >= elems.len() {
                Err(NgError::script(index_error_message("", name, ix, elems)))
            } else {
                Ok(elems[ix as usize].clone())
            }
        }
        // Read slicing: `read[:]`, `read[s:]`, `read[:e]`, and `read[s:e]`.
        (Read(_), IndexValue::Two(None, None)) => Ok(v.clone()),
        (Read(r), IndexValue::Two(Some(Integer(s)), None)) => read_slice(r, *s, r.len() as i64),
        (Read(r), IndexValue::Two(None, Some(Integer(e)))) => read_slice(r, 0, *e),
        (Read(r), IndexValue::Two(Some(Integer(s)), Some(Integer(e)))) => read_slice(r, *s, *e),
        _ => Err(NgError::script("_evalIndex: invalid operation")),
    }
}

/// Slice a read for `read[s:e]` (half-open), with bounds checking.
fn read_slice(r: &ShortRead, s: i64, e: i64) -> NgResult<NGLessObject> {
    if s < 0 || e < s || e as usize > r.len() {
        return Err(NgError::script(format!(
            "Invalid slice [{s}:{e}] of read of length {}.",
            r.len()
        )));
    }
    Ok(NGLessObject::Read(r.slice(s as usize, (e - s) as usize)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{BOp, UOp};
    use NGLessObject::*;

    #[test]
    fn add_integers_and_strings() {
        assert_eq!(
            eval_binary(BOp::Add, &Integer(40), &Integer(2)).unwrap(),
            Integer(42)
        );
        assert_eq!(
            eval_binary(BOp::Add, &String("a".into()), &String("b".into())).unwrap(),
            String("ab".into())
        );
    }

    #[test]
    fn subtract_integers_and_doubles() {
        assert_eq!(
            eval_binary(BOp::Sub, &Integer(40), &Integer(2)).unwrap(),
            Integer(38)
        );
        assert_eq!(
            eval_binary(BOp::Sub, &Integer(40), &Integer(-2)).unwrap(),
            Integer(42)
        );
        // Mixing an integer and a double yields a double.
        assert_eq!(
            eval_binary(BOp::Sub, &Integer(5), &Double(2.5)).unwrap(),
            Double(2.5)
        );
        assert_eq!(
            eval_binary(BOp::Sub, &Double(2.5), &Integer(5)).unwrap(),
            Double(-2.5)
        );
    }

    #[test]
    fn add_doubles() {
        assert_eq!(
            eval_binary(BOp::Add, &Double(1.0), &Double(2.0)).unwrap(),
            Double(3.0)
        );
        assert_eq!(
            eval_binary(BOp::Add, &Integer(1), &Double(2.0)).unwrap(),
            Double(3.0)
        );
    }

    #[test]
    fn unary_minus_on_double() {
        assert_eq!(eval_unary(UOp::Minus, &Double(3.5)).unwrap(), Double(-3.5));
    }

    #[test]
    fn comparisons() {
        assert_eq!(
            eval_binary(BOp::LT, &Integer(1), &Integer(2)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::EQ, &String("x".into()), &String("x".into())).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::GTE, &Double(2.0), &Integer(2)).unwrap(),
            Bool(true)
        );
    }

    #[test]
    fn unary_ops() {
        assert_eq!(eval_unary(UOp::Minus, &Integer(5)).unwrap(), Integer(-5));
        assert_eq!(eval_unary(UOp::Not, &Bool(false)).unwrap(), Bool(true));
        assert_eq!(
            eval_unary(UOp::Len, &List(vec![Integer(1), Integer(2)])).unwrap(),
            Integer(2)
        );
    }

    #[test]
    fn index_list() {
        let l = List(vec![Integer(10), Integer(20)]);
        assert_eq!(
            eval_index(&l, &IndexValue::One(Integer(1)), None).unwrap(),
            Integer(20)
        );
        assert!(eval_index(&l, &IndexValue::One(Integer(5)), None).is_err());
    }

    #[test]
    fn index_error_short_list_is_shown_in_full() {
        let l = vec![Integer(1), Integer(2), Integer(3)];
        let msg = index_error_message("", Some("x"), 3, &l);
        assert!(msg.contains("Index 3 is out of range for x, which has 3 elements"));
        assert!(msg.contains("x = [1, 2, 3]"));
        assert!(msg.contains("0-based indexing"));
    }

    #[test]
    fn index_error_long_list_is_abbreviated() {
        let l: Vec<_> = (0..2000).map(Integer).collect();
        let msg = index_error_message("", Some("x"), 5000, &l);
        assert!(msg.contains("[0, 1, 2, 3, 4, ... (1992 more) ..., 1997, 1998, 1999]"));
        assert!(!msg.contains("1000"));
        assert!(!msg.contains("0-based"));
    }

    #[test]
    fn index_error_argv_explains_missing_argument() {
        let argv = vec![String("script.ngl".into()), String("input".into())];
        let msg = index_error_message("", Some("ARGV"), 2, &argv);
        assert!(msg.contains("ARGV = ['script.ngl', 'input']"));
        assert!(msg.contains("ARGV[0] is the script name"));
        assert!(msg.contains("requires at least 2 command-line arguments, but 1 was given"));
    }

    #[test]
    fn index_error_empty_list() {
        let msg = index_error_message("", None, 0, &[]);
        assert!(msg.contains("for list, which has 0 elements (it is empty)"));
    }

    // Mirrors Tests.hs `case_bop_*`: integer comparison/arithmetic operators.
    #[test]
    fn integer_binary_ops() {
        let i = Integer;
        assert_eq!(eval_binary(BOp::GTE, &i(10), &i(10)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::GTE, &i(10), &i(11)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::GT, &i(10), &i(10)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::GT, &i(11), &i(10)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::LT, &i(10), &i(11)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::LT, &i(10), &i(10)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::LTE, &i(10), &i(10)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::LTE, &i(11), &i(10)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::EQ, &i(10), &i(10)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::EQ, &i(10), &i(0)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::NEQ, &i(0), &i(10)).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::NEQ, &i(10), &i(10)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::Add, &i(10), &i(10)).unwrap(), Integer(20));
        assert_eq!(eval_binary(BOp::Mul, &i(10), &i(0)).unwrap(), Integer(0));
        assert_eq!(eval_binary(BOp::Mul, &i(10), &i(10)).unwrap(), Integer(100));
    }

    #[test]
    fn integer_arithmetic_is_checked() {
        let i = Integer;
        assert_eq!(
            eval_binary(BOp::Add, &i(i64::MAX - 1), &i(1)).unwrap(),
            i(i64::MAX)
        );
        assert!(eval_binary(BOp::Add, &i(i64::MAX), &i(1)).is_err());
        assert!(eval_binary(BOp::Add, &i(i64::MIN), &i(-1)).is_err());
        assert_eq!(
            eval_binary(BOp::Sub, &i(i64::MIN + 1), &i(1)).unwrap(),
            i(i64::MIN)
        );
        assert!(eval_binary(BOp::Sub, &i(i64::MIN), &i(1)).is_err());
        assert!(eval_binary(BOp::Sub, &i(0), &i(i64::MIN)).is_err());
        assert!(eval_binary(BOp::Mul, &i(1 << 32), &i(1 << 31)).is_err());
        assert!(eval_binary(BOp::Mul, &i(i64::MIN), &i(-1)).is_err());
        assert_eq!(eval_unary(UOp::Minus, &i(i64::MAX)).unwrap(), i(-i64::MAX));
        assert!(eval_unary(UOp::Minus, &i(i64::MIN)).is_err());
    }

    #[test]
    fn integer_comparisons_are_exact() {
        let i = Integer;
        let two53 = 1i64 << 53;
        assert_eq!(
            eval_binary(BOp::EQ, &i(two53), &i(two53 + 1)).unwrap(),
            Bool(false)
        );
        assert_eq!(
            eval_binary(BOp::LT, &i(two53), &i(two53 + 1)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::LT, &i(i64::MAX - 1), &i(i64::MAX)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::GT, &i(i64::MIN + 1), &i(i64::MIN)).unwrap(),
            Bool(true)
        );
        // Mixed integer/double comparisons do not round the integer.
        let d = Double(two53 as f64);
        assert_eq!(eval_binary(BOp::EQ, &i(two53), &d).unwrap(), Bool(true));
        assert_eq!(
            eval_binary(BOp::EQ, &i(two53 + 1), &d).unwrap(),
            Bool(false)
        );
        assert_eq!(eval_binary(BOp::GT, &i(two53 + 1), &d).unwrap(), Bool(true));
        assert_eq!(eval_binary(BOp::LT, &d, &i(two53 + 1)).unwrap(), Bool(true));
        assert_eq!(
            eval_binary(BOp::LT, &i(i64::MAX), &Double(9.3e18)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::EQ, &i(i64::MAX), &Double(i64::MAX as f64)).unwrap(),
            Bool(false)
        );
        assert_eq!(
            eval_binary(BOp::LT, &i(0), &Double(0.5)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::GT, &i(0), &Double(-0.5)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::GT, &i(-1), &Double(-1.5)).unwrap(),
            Bool(true)
        );
        assert_eq!(
            eval_binary(BOp::EQ, &i(3), &Double(3.0)).unwrap(),
            Bool(true)
        );
        let nan = Double(f64::NAN);
        assert_eq!(eval_binary(BOp::EQ, &i(1), &nan).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::LT, &nan, &i(1)).unwrap(), Bool(false));
        assert_eq!(eval_binary(BOp::NEQ, &i(1), &nan).unwrap(), Bool(true));
    }

    // Mirrors Tests.hs `case_bop_add_path_*`: the `</>` path-append operator.
    #[test]
    fn path_append_op() {
        let pa = |a: &str, b: &str| {
            eval_binary(BOp::PathAppend, &String(a.into()), &String(b.into())).unwrap()
        };
        assert_eq!(pa("dir", "file"), String("dir/file".into()));
        assert_eq!(pa("dir/subdir", "file"), String("dir/subdir/file".into()));
        assert_eq!(pa("dir/subdir/", "file"), String("dir/subdir/file".into()));
        assert_eq!(
            pa("../dir/subdir/", "file"),
            String("../dir/subdir/file".into())
        );
        assert_eq!(
            pa("/abs/dir/subdir/", "file"),
            String("/abs/dir/subdir/file".into())
        );
    }

    // Mirrors Tests.hs `case_uop_minus_*`.
    #[test]
    fn unary_minus() {
        assert_eq!(eval_unary(UOp::Minus, &Integer(10)).unwrap(), Integer(-10));
        assert_eq!(eval_unary(UOp::Minus, &Integer(-10)).unwrap(), Integer(10));
    }

    // Mirrors Tests.hs `case_pre_process_length_1` and `case_pre_process_indexation_1..3`:
    // `len(read)` and `read[a:b]` slicing on a ShortRead. The qualities are the raw byte values
    // of "aa`aaaaa" (a=97, `=96), matching the Haskell `sr` helper.
    #[test]
    fn read_length_and_slicing() {
        let quals: Vec<i8> = b"aa`aaaaa".iter().map(|&b| b as i8).collect();
        let read = || NGLessObject::Read(ShortRead::new("@IRIS", "AGTACCAA", quals.clone()));

        assert_eq!(eval_unary(UOp::Len, &read()).unwrap(), Integer(8));

        // read[5:] -> "CAA"
        assert_eq!(
            eval_index(&read(), &IndexValue::Two(Some(Integer(5)), None), None).unwrap(),
            NGLessObject::Read(ShortRead::new("@IRIS", "CAA", vec![97, 97, 97]))
        );
        // read[:3] -> "AGT"
        assert_eq!(
            eval_index(&read(), &IndexValue::Two(None, Some(Integer(3))), None).unwrap(),
            NGLessObject::Read(ShortRead::new("@IRIS", "AGT", vec![97, 97, 96]))
        );
        // read[2:5] -> "TAC"
        assert_eq!(
            eval_index(
                &read(),
                &IndexValue::Two(Some(Integer(2)), Some(Integer(5))),
                None
            )
            .unwrap(),
            NGLessObject::Read(ShortRead::new("@IRIS", "TAC", vec![96, 97, 97]))
        );
        // read[:] -> the whole read
        assert_eq!(
            eval_index(&read(), &IndexValue::Two(None, None), None).unwrap(),
            read()
        );
    }

    #[test]
    fn double_formatting() {
        // Matches Haskell's `show` for Double, including its scientific-notation threshold.
        assert_eq!(show_double(1.0), "1.0");
        assert_eq!(show_double(1.5), "1.5");
        assert_eq!(show_double(36.0), "36.0");
        assert_eq!(show_double(0.0), "0.0");
        assert_eq!(show_double(29.0 / 74.0), "0.3918918918918919");
        // Magnitude < 0.1 switches to scientific notation, like Haskell.
        assert_eq!(show_double(3.0 / 77.0), "3.896103896103896e-2");
        assert_eq!(show_double(0.005), "5.0e-3");
        assert_eq!(show_double(7.0e7), "7.0e7");
        assert_eq!(show_double(7_000_000.0), "7000000.0");
        assert_eq!(show_double(-1.5), "-1.5");
    }
}
