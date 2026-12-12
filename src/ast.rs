//! Abstract syntax tree for the NGLess language.
//!
//! Mirrors `NGLess/Language.hs`. The runtime value type (`NGLessObject`) lives in `values.rs`; the
//! AST here is what the front end (tokenizer → parser → type checker → validation) and the
//! post-typecheck transforms need. `Optimized` (see [`OptimizedExpression`]) is generated only by
//! those transforms, never parsed from user input.

use std::fmt;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Variable(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FuncName(pub String);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct MethodName(pub String);

/// Unary operators.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UOp {
    Len,
    Minus,
    Not,
}

/// Binary operators. Note there is no division operator in NGLess.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BOp {
    Add,
    Sub,
    Mul,
    GT,
    GTE,
    LT,
    LTE,
    EQ,
    NEQ,
    PathAppend,
}

/// What is inside an index expression: `[a]` (One) or `[a:b]` (Two).
#[derive(Clone, Debug, PartialEq)]
pub enum Index {
    One(Box<Expression>),
    Two(Option<Box<Expression>>, Option<Box<Expression>>),
}

/// A block, as in `f(a) using |var|:` followed by an indented body.
#[derive(Clone, Debug, PartialEq)]
pub struct Block {
    pub variable: Variable,
    pub body: Box<Expression>,
}

/// Static (declared/inferred) types of the language.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NGLType {
    String,
    Integer,
    Double,
    Bool,
    Symbol,
    Filename,
    Read,
    ReadSet,
    MappedRead,
    MappedReadSet,
    SequenceSet,
    Counts,
    Void,
    Union(Vec<NGLType>),
    Any,
    List(Box<NGLType>),
}

/// An internally-generated, optimized expression (mirrors `OptimizedExpression` in
/// `Language.hs`). These never appear in user scripts; they are produced by post-typecheck
/// transforms (see `transform.rs`) to special-case hot patterns inside `preprocess` blocks.
#[derive(Clone, Debug, PartialEq)]
pub enum OptimizedExpression {
    /// `if len(read) <op> <int>: discard` — the block variable, the comparison operator (one of
    /// `<`/`<=`/`>`/`>=`), and the integer threshold.
    LenThresholdDiscard(Variable, BOp, i64),
    /// `read = substrim(read, min_quality=<int>)` (the same variable on both sides) — the block
    /// variable and the `min_quality` threshold. Applies `substrim` in place without rebuilding the
    /// intermediate `NGLessObject`.
    SubstrimReassign(Variable, i64),
}

/// The main AST type.
#[derive(Clone, Debug, PartialEq)]
pub enum Expression {
    /// Variable lookup, carrying an optional inferred type.
    Lookup(Option<NGLType>, Variable),
    ConstStr(String),
    ConstInt(i64),
    ConstDouble(f64),
    ConstBool(bool),
    ConstSymbol(String),
    BuiltinConstant(Variable),
    ListExpression(Vec<Expression>),
    Continue,
    Discard,
    UnaryOp(UOp, Box<Expression>),
    BinaryOp(BOp, Box<Expression>, Box<Expression>),
    /// `if c: t else: f`
    Condition(Box<Expression>, Box<Expression>, Box<Expression>),
    IndexExpression(Box<Expression>, Index),
    Assignment(Variable, Box<Expression>),
    FunctionCall(
        FuncName,
        Box<Expression>,
        Vec<(Variable, Expression)>,
        Option<Block>,
    ),
    MethodCall(
        MethodName,
        Box<Expression>,
        Option<Box<Expression>>,
        Vec<(Variable, Expression)>,
    ),
    Sequence(Vec<Expression>),
    /// An internally-generated optimized expression (see [`OptimizedExpression`]). Produced by a
    /// post-typecheck transform; never parsed from user input.
    Optimized(OptimizedExpression),
}

/// Module import information (the header `import "name" version "v"`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ModInfo {
    Import { name: String, version: String },
    LocalImport { name: String, version: String },
}

impl ModInfo {
    pub fn name(&self) -> &str {
        match self {
            ModInfo::Import { name, .. } | ModInfo::LocalImport { name, .. } => name,
        }
    }
    pub fn version(&self) -> &str {
        match self {
            ModInfo::Import { version, .. } | ModInfo::LocalImport { version, .. } => version,
        }
    }
}

/// Script header: the version declaration plus module imports.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Header {
    pub version: String,
    pub modules: Vec<ModInfo>,
}

/// A parsed script: an optional header followed by line-numbered expressions.
#[derive(Clone, Debug, PartialEq)]
pub struct Script {
    pub header: Option<Header>,
    pub body: Vec<(usize, Expression)>,
}

impl fmt::Display for FuncName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl fmt::Display for MethodName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

/// The type as it is written in the NGLess documentation (`ReadSet`, `[String]`, ...), for
/// error messages.
impl fmt::Display for NGLType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            NGLType::String => f.write_str("String"),
            NGLType::Integer => f.write_str("Integer"),
            NGLType::Double => f.write_str("Double"),
            NGLType::Bool => f.write_str("Bool"),
            NGLType::Symbol => f.write_str("Symbol"),
            NGLType::Filename => f.write_str("Filename"),
            NGLType::Read => f.write_str("Read"),
            NGLType::ReadSet => f.write_str("ReadSet"),
            NGLType::MappedRead => f.write_str("MappedRead"),
            NGLType::MappedReadSet => f.write_str("MappedReadSet"),
            NGLType::SequenceSet => f.write_str("SequenceSet"),
            NGLType::Counts => f.write_str("Counts"),
            NGLType::Void => f.write_str("Void"),
            NGLType::Any => f.write_str("any type"),
            NGLType::List(t) => write!(f, "[{t}]"),
            NGLType::Union(ts) => {
                let names: Vec<String> = ts.iter().map(|t| t.to_string()).collect();
                match names.split_last() {
                    Some((last, [])) => f.write_str(last),
                    Some((last, init)) => write!(f, "{} or {last}", init.join(", ")),
                    None => f.write_str("Void"),
                }
            }
        }
    }
}

/// The expression written back as (single-line) NGLess source, for error messages. A block body
/// is abbreviated to `...`.
impl fmt::Display for Expression {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fn kwargs(f: &mut fmt::Formatter<'_>, kws: &[(Variable, Expression)]) -> fmt::Result {
            for (Variable(k), v) in kws {
                write!(f, ", {k}={v}")?;
            }
            Ok(())
        }
        match self {
            Expression::Lookup(_, Variable(v)) | Expression::BuiltinConstant(Variable(v)) => {
                f.write_str(v)
            }
            Expression::ConstStr(s) => write!(f, "{s:?}"),
            Expression::ConstInt(i) => write!(f, "{i}"),
            Expression::ConstDouble(d) => write!(f, "{d}"),
            Expression::ConstBool(b) => f.write_str(if *b { "True" } else { "False" }),
            Expression::ConstSymbol(s) => write!(f, "{{{s}}}"),
            Expression::ListExpression(es) => {
                f.write_str("[")?;
                for (i, e) in es.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{e}")?;
                }
                f.write_str("]")
            }
            Expression::Continue => f.write_str("continue"),
            Expression::Discard => f.write_str("discard"),
            Expression::UnaryOp(UOp::Len, e) => write!(f, "len({e})"),
            Expression::UnaryOp(UOp::Minus, e) => write!(f, "-{e}"),
            Expression::UnaryOp(UOp::Not, e) => write!(f, "not {e}"),
            Expression::BinaryOp(op, a, b) => {
                let sym = match op {
                    BOp::Add => "+",
                    BOp::Sub => "-",
                    BOp::Mul => "*",
                    BOp::GT => ">",
                    BOp::GTE => ">=",
                    BOp::LT => "<",
                    BOp::LTE => "<=",
                    BOp::EQ => "==",
                    BOp::NEQ => "!=",
                    BOp::PathAppend => "</>",
                };
                write!(f, "{a} {sym} {b}")
            }
            Expression::Condition(c, _, _) => write!(f, "if {c}: ..."),
            Expression::IndexExpression(e, Index::One(i)) => write!(f, "{e}[{i}]"),
            Expression::IndexExpression(e, Index::Two(a, b)) => {
                write!(f, "{e}[")?;
                if let Some(a) = a {
                    write!(f, "{a}")?;
                }
                f.write_str(":")?;
                if let Some(b) = b {
                    write!(f, "{b}")?;
                }
                f.write_str("]")
            }
            Expression::Assignment(Variable(v), e) => write!(f, "{v} = {e}"),
            Expression::FunctionCall(FuncName(name), arg, kws, block) => {
                write!(f, "{name}({arg}")?;
                kwargs(f, kws)?;
                f.write_str(")")?;
                if let Some(Block {
                    variable: Variable(v),
                    ..
                }) = block
                {
                    write!(f, " using |{v}|: ...")?;
                }
                Ok(())
            }
            Expression::MethodCall(MethodName(m), obj, arg, kws) => {
                write!(f, "{obj}.{m}(")?;
                match arg {
                    Some(a) => {
                        write!(f, "{a}")?;
                        kwargs(f, kws)?;
                    }
                    None => {
                        for (i, (Variable(k), v)) in kws.iter().enumerate() {
                            if i > 0 {
                                f.write_str(", ")?;
                            }
                            write!(f, "{k}={v}")?;
                        }
                    }
                }
                f.write_str(")")
            }
            Expression::Sequence(_) => f.write_str("..."),
            Expression::Optimized(_) => f.write_str("..."),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn types_and_expressions_display_as_source() {
        assert_eq!(
            NGLType::List(Box::new(NGLType::String)).to_string(),
            "[String]"
        );
        assert_eq!(
            NGLType::Union(vec![NGLType::String, NGLType::Integer, NGLType::Double]).to_string(),
            "String, Integer or Double"
        );
        let e = Expression::MethodCall(
            MethodName("filter".into()),
            Box::new(Expression::Lookup(None, Variable("mr".into()))),
            None,
            vec![(Variable("min_identity_pc".into()), Expression::ConstInt(90))],
        );
        assert_eq!(e.to_string(), "mr.filter(min_identity_pc=90)");
        let e = Expression::BinaryOp(
            BOp::LT,
            Box::new(Expression::UnaryOp(
                UOp::Len,
                Box::new(Expression::Lookup(None, Variable("r".into()))),
            )),
            Box::new(Expression::ConstStr("45".into())),
        );
        assert_eq!(e.to_string(), "len(r) < \"45\"");
    }
}
