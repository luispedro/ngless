//! Parser for the NGLess language.
//!
//! Mirrors `NGLess/Parse.hs`. The original is a Parsec parser that uses `try` (backtracking)
//! extensively and ordered choice (`<|>`). This is a hand-written recursive-descent parser
//! over the token stream that uses full backtracking with ordered choice; for any input that
//! parses successfully it produces the same AST. Parse-error *messages* are not (yet)
//! byte-identical to the Haskell ones.
//!
//! Backtracking re-parses the same tokens: `left_expression` tries a method call, an index
//! expression and a plain base expression, all starting with the same base expression, and
//! `indexing` tries `[a:b]` before `[a]`. Unchecked, that is exponential in the nesting depth
//! (`x = [[[[...` with 20 brackets took minutes), so `base_expression` and `binary_expression`
//! are memoised by position (packrat parsing). Nesting is also capped at [`MAX_NESTING`] levels:
//! the parser and the later passes (type checking, validation, transforms, interpretation) all
//! recurse over the expression tree, and an unbounded depth overflows the stack.

use std::collections::{BTreeSet, HashMap};

use crate::ast::*;
use crate::errors::{NgError, NgResult};
use crate::tokens::{tokenize, PosToken, Token};

/// Maximum nesting depth of an expression (parentheses, lists, function arguments, unary and
/// chained binary operators, `if`/`using` blocks, ...). Real scripts nest a handful of levels;
/// the cap only exists so that a pathological script is an error instead of a stack overflow.
pub const MAX_NESTING: usize = 256;

/// Binding strength of each binary operator; a higher number binds tighter. The levels mirror the
/// usual ones (and Python's): multiplication binds tighter than addition/subtraction, which bind
/// tighter than the comparisons. `</>` is a string concatenation, so it sits with `+`.
fn precedence(op: BOp) -> u8 {
    match op {
        BOp::EQ | BOp::NEQ | BOp::LT | BOp::LTE | BOp::GT | BOp::GTE => 1,
        BOp::Add | BOp::Sub | BOp::PathAppend => 2,
        BOp::Mul => 3,
    }
}

/// Remove spaces that do not follow newlines, and any spaces/newlines between brackets
/// (round or square). Mirrors `_cleanupindents` in Parse.hs.
pub fn cleanup_indents(toks: &[PosToken]) -> Vec<PosToken> {
    fn is_open(o: char) -> bool {
        o == '(' || o == '['
    }
    fn close_of(o: char) -> char {
        match o {
            '[' => ']',
            '(' => ')',
            _ => unreachable!("we should not close anything but [ & ("),
        }
    }
    let is_newline = |t: &Token| matches!(t, Token::NewLine);
    let is_indent = |t: &Token| matches!(t, Token::Indent(_));

    let mut out = Vec::with_capacity(toks.len());
    let mut stack: Vec<char> = Vec::new();
    let mut i = 0;
    while i < toks.len() {
        let t = &toks[i];
        // clause 1: an opening operator (regardless of stack)
        if let Token::Operator(o) = t.tok {
            if is_open(o) {
                out.push(t.clone());
                stack.push(close_of(o));
                i += 1;
                continue;
            }
        }
        // clause 2: a matching closing operator
        if let Some(&c) = stack.last() {
            if let Token::Operator(cp) = t.tok {
                if cp == c {
                    out.push(t.clone());
                    stack.pop();
                    i += 1;
                    continue;
                }
            }
        }
        // clauses 3 & 4: inside brackets, drop newlines and indents
        if !stack.is_empty() && (is_newline(&t.tok) || is_indent(&t.tok)) {
            i += 1;
            continue;
        }
        if stack.is_empty() {
            // clause 5: NewLine Indent NewLine -> drop the NewLine and Indent, keep from 2nd NL
            if is_newline(&t.tok)
                && i + 2 < toks.len()
                && is_indent(&toks[i + 1].tok)
                && is_newline(&toks[i + 2].tok)
            {
                i += 2;
                continue;
            }
            // clause 6: NewLine Indent <other> -> keep both
            if is_newline(&t.tok) && i + 1 < toks.len() && is_indent(&toks[i + 1].tok) {
                out.push(toks[i].clone());
                out.push(toks[i + 1].clone());
                i += 2;
                continue;
            }
            // clause 7: a leading indent (not after newline) -> drop
            if is_indent(&t.tok) {
                i += 1;
                continue;
            }
        }
        // default: keep
        out.push(t.clone());
        i += 1;
    }
    out
}

/// Parse a full script. `req_version` mirrors the `reqversion` argument: whether the
/// `ngless "x.y"` header is mandatory. When it is not (an inline script, `ngless -e`), the script
/// may also start with `import` lines and no version declaration: the header's `version` is then
/// empty, and the caller fills in the current version.
pub fn parse_ngless(fname: &str, req_version: bool, input: &str) -> NgResult<Script> {
    let toks = tokenize(fname, input)?;
    let cleaned = cleanup_indents(&toks);
    let mut p = Parser::new(cleaned);
    let parsed = parse_script(&mut p, fname, req_version, input);
    if let Some(line) = p.too_deep {
        return Err(NgError::script(format!(
            "Parsing error on '{fname}' (line {line}): expression is nested too deeply (the \
             maximum is {MAX_NESTING} levels)"
        )));
    }
    if parsed.is_ok() {
        for line in &p.unindented_blocks {
            crate::output::warn(
                *line,
                &format!(
                    "In '{fname}', the block starting on line {line} is not indented more than \
                     the line that opens it (the `if`, `else` or `using` line). Indent it to make \
                     the structure of the script clear: this may become an error in a future \
                     version of NGLess."
                ),
            );
        }
    }
    parsed
}

fn parse_script(p: &mut Parser, fname: &str, req_version: bool, input: &str) -> NgResult<Script> {
    let header = if req_version {
        Some(
            p.opt(|p| p.ngless_header())
                .ok_or_else(|| missing_header_error(p, fname, input))?,
        )
    } else {
        p.opt(|p| p.ngless_header())
            .or_else(|| p.opt(|p| p.imports_only_header()))
    };
    while p.eol().is_some() {}
    let body = p.nglbody()?;
    if !p.at_end() {
        return Err(p.syntax_error(fname, input));
    }
    Ok(Script { header, body })
}

/// The error for a script that does not start with a valid `ngless "x.y"` line.
fn missing_header_error(p: &Parser, fname: &str, input: &str) -> NgError {
    let first = p
        .toks
        .iter()
        .find(|t| !matches!(t.tok, Token::NewLine | Token::Indent(_)));
    let detail = match first {
        Some(t) if t.tok == Token::Reserved("ngless".into()) => {
            let next = p.toks.iter().skip_while(|x| !std::ptr::eq(*x, t)).nth(1);
            match next.map(|n| &n.tok) {
                Some(Token::Expr(Expression::ConstStr(_))) => {
                    "the version declaration must be on a line of its own".to_string()
                }
                _ => "the version must be a quoted string".to_string(),
            }
        }
        Some(_) => "the first line of a script must declare the NGLess version".to_string(),
        None => "the script is empty".to_string(),
    };
    let (line, col) = first.map(|t| (t.line, t.col)).unwrap_or((1, 1));
    NgError::script(format!(
        "Parsing error on '{fname}' (line {line}, column {col}): {detail}{}\n\nA script must \
         start with a version declaration, such as:\n\n    ngless \"1.7\"",
        source_excerpt(input, line, col)
    ))
}

/// The source line `line` with a caret under column `col` (both 1-based), for an error message.
fn source_excerpt(input: &str, line: usize, col: usize) -> String {
    match input.lines().nth(line.saturating_sub(1)) {
        Some(text) => {
            let pad: String = text
                .chars()
                .take(col.saturating_sub(1))
                .map(|c| if c == '\t' { '\t' } else { ' ' })
                .collect();
            format!("\n    {text}\n    {pad}^")
        }
        None => String::new(),
    }
}

/// A token as the user wrote it, for an error message.
fn describe_token(tok: &Token) -> String {
    match tok {
        Token::NewLine => "end of line".to_string(),
        Token::Indent(n) => format!("indentation ({n} spaces)"),
        Token::Operator(c) => format!("'{c}'"),
        Token::Reserved(r) => format!("keyword '{r}'"),
        Token::Word(w) => format!("'{w}'"),
        Token::Bop(b) => format!("operator '{}'", bop_symbol(*b)),
        Token::Expr(Expression::ConstStr(s)) => format!("string {s:?}"),
        Token::Expr(Expression::ConstInt(i)) => format!("number {i}"),
        Token::Expr(Expression::ConstDouble(d)) => format!("number {d}"),
        Token::Expr(Expression::ConstBool(b)) => {
            format!("'{}'", if *b { "True" } else { "False" })
        }
        Token::Expr(Expression::ConstSymbol(s)) => format!("symbol {{{s}}}"),
        Token::Expr(Expression::BuiltinConstant(Variable(v))) => format!("'{v}'"),
        Token::Expr(_) => "a value".to_string(),
    }
}

fn bop_symbol(b: BOp) -> &'static str {
    match b {
        BOp::Add => "+",
        BOp::Sub => "-",
        BOp::Mul => "*",
        BOp::EQ => "==",
        BOp::NEQ => "!=",
        BOp::LT => "<",
        BOp::LTE => "<=",
        BOp::GT => ">",
        BOp::GTE => ">=",
        BOp::PathAppend => "</>",
    }
}

struct Parser {
    toks: Vec<PosToken>,
    pos: usize,
    /// Indentation of the block being parsed (0 at the top level). An `else` must be at the same
    /// indentation as its `if`.
    level: usize,
    /// Current nesting depth (see [`MAX_NESTING`]).
    depth: usize,
    /// Set (to the line) when [`MAX_NESTING`] is exceeded: from then on every parser fails, so the
    /// parse unwinds and `parse_ngless` reports the nesting error.
    too_deep: Option<usize>,
    /// Packrat memo tables, keyed by (position, block level[, minimum precedence]); the value is
    /// the result and the position after it. Cleared at each top-level statement, since parsing
    /// never goes back to an earlier statement.
    memo_base: HashMap<(usize, usize), Option<(Expression, usize)>>,
    memo_binary: HashMap<(usize, usize, u8), Option<(Expression, usize)>>,
    /// The furthest token position at which a parse attempt failed, and what was expected there
    /// (for the error message: with full backtracking, the furthest failure is almost always where
    /// the actual mistake is).
    furthest: usize,
    expected: BTreeSet<String>,
    /// Lines that open a block whose body is not indented more than the enclosing level.
    unindented_blocks: BTreeSet<usize>,
}

impl Parser {
    fn new(toks: Vec<PosToken>) -> Self {
        Parser {
            toks,
            pos: 0,
            level: 0,
            depth: 0,
            too_deep: None,
            memo_base: HashMap::new(),
            memo_binary: HashMap::new(),
            furthest: 0,
            expected: BTreeSet::new(),
            unindented_blocks: BTreeSet::new(),
        }
    }

    /// Record that `what` was expected at the current position (and was not found).
    fn expect(&mut self, what: impl Into<String>) {
        if self.pos > self.furthest {
            self.furthest = self.pos;
            self.expected.clear();
        }
        if self.pos == self.furthest {
            self.expected.insert(what.into());
        }
    }

    /// Build the error for a script that could not be parsed, located at the furthest failure.
    fn syntax_error(&self, fname: &str, input: &str) -> NgError {
        let pos = self.furthest.max(self.pos);
        let tok = self.toks.get(pos);
        let (line, col) = match tok {
            Some(t) => (t.line, t.col),
            None => {
                let n = input.lines().count().max(1);
                (
                    n,
                    input
                        .lines()
                        .last()
                        .map(|l| l.chars().count() + 1)
                        .unwrap_or(1),
                )
            }
        };
        let found = match tok {
            Some(t) => describe_token(&t.tok),
            None => "end of file".to_string(),
        };
        let mut msg =
            format!("Parsing error on '{fname}' (line {line}, column {col}): unexpected {found}");
        let expected: Vec<&String> = if pos == self.furthest {
            self.expected.iter().collect()
        } else {
            Vec::new()
        };
        if !expected.is_empty() && expected.len() <= 4 {
            let list: Vec<&str> = expected.iter().map(|s| s.as_str()).collect();
            let list = match list.split_last() {
                Some((last, [])) => last.to_string(),
                Some((last, init)) => format!("{} or {last}", init.join(", ")),
                None => String::new(),
            };
            msg.push_str(&format!(" (expected {list})"));
        }
        msg.push_str(&source_excerpt(input, line, col));
        if let Some(hint) = self.hint(pos) {
            msg.push_str("\n\n");
            msg.push_str(&hint);
        }
        NgError::script(msg)
    }

    /// A hint for a common mistake around the error position.
    fn hint(&self, pos: usize) -> Option<String> {
        let tok_at = |i: usize| self.toks.get(i).map(|t| &t.tok);
        let here = tok_at(pos);
        let prev = pos.checked_sub(1).and_then(tok_at);
        let line = self.toks.get(pos).map(|t| t.line);
        let first_on_line = line.and_then(|l| {
            self.toks
                .iter()
                .find(|t| t.line == l && !matches!(t.tok, Token::Indent(_)))
                .map(|t| &t.tok)
        });
        let line_starts_with_if = first_on_line == Some(&Token::Reserved("if".into()));
        let is_word = |t: Option<&Token>, w: &str| matches!(t, Some(Token::Word(x)) if x == w);
        if is_word(here, "elif") || is_word(prev, "elif") || is_word(first_on_line, "elif") {
            return Some(
                "NGLess has no `elif`: use `else:` and then an indented `if` inside it."
                    .to_string(),
            );
        }
        if here == Some(&Token::Operator('=')) && line_starts_with_if {
            return Some("To compare two values, use `==` (a single `=` is an assignment).".into());
        }
        if here == Some(&Token::Operator('=')) {
            if let Some(Token::Expr(Expression::BuiltinConstant(Variable(v)))) = prev {
                return Some(format!(
                    "`{v}` is a built-in constant and cannot be assigned to."
                ));
            }
            if let Some(Token::Reserved(r)) = prev {
                return Some(format!(
                    "`{r}` is a reserved word in NGLess and cannot be used as a variable name."
                ));
            }
        }
        if is_word(here, "else") || is_word(prev, "else") {
            return None;
        }
        if here == Some(&Token::Reserved("else".into())) {
            return Some(
                "An `else` must be at the same indentation as its `if`, and directly follow the \
                 `if` block."
                    .to_string(),
            );
        }
        if matches!(here, Some(Token::Indent(_))) {
            return Some(
                "The lines of a block must all have the same indentation, and a block is only \
                 started by a line ending in ':' (`if ...:`, `else:`, `using |x|:`)."
                    .to_string(),
            );
        }
        None
    }

    /// Run `f` one nesting level deeper, failing once [`MAX_NESTING`] is exceeded (or was before).
    /// `extra` is nesting that `f` builds without recursing (a chain of binary operators).
    fn nested<T>(&mut self, extra: usize, f: impl FnOnce(&mut Self) -> Option<T>) -> Option<T> {
        if self.too_deep.is_some() {
            return None;
        }
        if self.depth + extra >= MAX_NESTING {
            self.too_deep = Some(self.cur_line());
            return None;
        }
        self.depth += 1;
        let r = f(self);
        self.depth -= 1;
        // A failure deeper down must not be backtracked into an alternative parse.
        if self.too_deep.is_some() {
            return None;
        }
        r
    }

    /// Look up (or compute and store) a memoised parse starting at the current position. On
    /// failure the position is restored, so callers see the same behaviour as without the memo.
    fn memoised<K: std::hash::Hash + Eq>(
        &mut self,
        key: K,
        table: fn(&mut Self) -> &mut HashMap<K, Option<(Expression, usize)>>,
        f: impl FnOnce(&mut Self) -> Option<Expression>,
    ) -> Option<Expression> {
        if let Some(r) = table(self).get(&key) {
            return r.clone().map(|(e, end)| {
                self.pos = end;
                e
            });
        }
        let start = self.pos;
        let r = f(self);
        if r.is_none() {
            self.pos = start;
        }
        if self.too_deep.is_none() {
            let entry = r.clone().map(|e| (e, self.pos));
            table(self).insert(key, entry);
        }
        r
    }

    fn at_end(&self) -> bool {
        self.pos >= self.toks.len()
    }

    fn peek(&self) -> Option<&PosToken> {
        self.toks.get(self.pos)
    }

    fn cur_line(&self) -> usize {
        self.peek().map(|t| t.line).unwrap_or(0)
    }

    /// Run `f`; if it returns `None`, restore the position (full backtracking, like `try`).
    fn opt<T>(&mut self, f: impl FnOnce(&mut Self) -> Option<T>) -> Option<T> {
        let save = self.pos;
        match f(self) {
            Some(x) => Some(x),
            None => {
                self.pos = save;
                None
            }
        }
    }

    // --- token-level parsers -------------------------------------------------

    fn operator(&mut self, c: char) -> Option<()> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Operator(o),
                ..
            }) if *o == c => {
                self.pos += 1;
                Some(())
            }
            _ => {
                self.expect(format!("'{c}'"));
                None
            }
        }
    }

    fn word(&mut self) -> Option<String> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Word(w),
                ..
            }) => {
                let w = w.clone();
                self.pos += 1;
                Some(w)
            }
            _ => {
                self.expect("a name");
                None
            }
        }
    }

    fn match_word(&mut self, w: &str) -> Option<()> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Word(w2),
                ..
            }) if w2 == w => {
                self.pos += 1;
                Some(())
            }
            _ => {
                self.expect(format!("'{w}'"));
                None
            }
        }
    }

    fn reserved(&mut self, r: &str) -> Option<()> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Reserved(r2),
                ..
            }) if r2 == r => {
                self.pos += 1;
                Some(())
            }
            _ => {
                self.expect(format!("'{r}'"));
                None
            }
        }
    }

    fn eol(&mut self) -> Option<()> {
        match self.peek() {
            Some(PosToken {
                tok: Token::NewLine,
                ..
            }) => {
                self.pos += 1;
                Some(())
            }
            _ => {
                self.expect("end of line");
                None
            }
        }
    }

    fn indentation(&mut self) -> Option<usize> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Indent(i),
                ..
            }) => {
                let i = *i;
                self.pos += 1;
                Some(i)
            }
            _ => None,
        }
    }

    /// The binary operator at the current position, without consuming it.
    fn peek_binop(&self) -> Option<BOp> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Bop(b), ..
            }) => Some(*b),
            // `-` is tokenized as a plain operator (not a `Bop`) because it is also the unary
            // minus. It is only read as subtraction here, i.e. in operator position, after a
            // left operand has already been parsed; `left_expression` tries `uoperator` first,
            // so `-3`, `f(-3)` and `5 - -3` all still get the unary reading where appropriate.
            Some(PosToken {
                tok: Token::Operator('-'),
                ..
            }) => Some(BOp::Sub),
            _ => None,
        }
    }

    fn rawexpr(&mut self) -> Option<Expression> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Expr(e),
                ..
            }) => {
                let e = e.clone();
                self.pos += 1;
                Some(e)
            }
            _ => {
                self.expect("a value");
                None
            }
        }
    }

    fn string_const(&mut self) -> Option<String> {
        match self.peek() {
            Some(PosToken {
                tok: Token::Expr(Expression::ConstStr(s)),
                ..
            }) => {
                let s = s.clone();
                self.pos += 1;
                Some(s)
            }
            _ => {
                self.expect("a string");
                None
            }
        }
    }

    fn variable(&mut self) -> Option<Variable> {
        self.word().map(Variable)
    }

    // --- grammar -------------------------------------------------------------

    fn nglbody(&mut self) -> NgResult<Vec<(usize, Expression)>> {
        let mut out = Vec::new();
        if self.at_end() {
            return Ok(out);
        }
        loop {
            self.memo_base.clear();
            self.memo_binary.clear();
            let line = self.cur_line();
            match self.opt(|p| p.expression()) {
                Some(e) => out.push((line, e)),
                None => break,
            }
        }
        Ok(out)
    }

    fn expression(&mut self) -> Option<Expression> {
        let e = self.nested(0, |p| p.expression_inner())?;
        while self.eol().is_some() {}
        Some(e)
    }

    fn expression_inner(&mut self) -> Option<Expression> {
        if let Some(e) = self.opt(|p| p.conditional()) {
            return Some(e);
        }
        if self.opt(|p| p.reserved("discard")).is_some() {
            return Some(Expression::Discard);
        }
        if self.opt(|p| p.reserved("continue")).is_some() {
            return Some(Expression::Continue);
        }
        if let Some(e) = self.opt(|p| p.assignment()) {
            return Some(e);
        }
        self.opt(|p| p.innerexpression())
    }

    fn innerexpression(&mut self) -> Option<Expression> {
        self.binary_expression(0)
    }

    /// Parse a chain of binary operators by precedence climbing: parse a left operand, then keep
    /// absorbing operators that bind at least as tightly as `min_prec`. All the operators are
    /// left-associative, and the precedence levels are the familiar ones (see [`precedence`]), so
    /// `10 - 4 - 3` is `(10 - 4) - 3` and `1 + 2 * 3` is `1 + (2 * 3)`, as in Python.
    ///
    /// The loop never crosses a newline, because `peek_binop` only matches operator tokens.
    fn binary_expression(&mut self, min_prec: u8) -> Option<Expression> {
        let key = (self.pos, self.level, min_prec);
        self.memoised(
            key,
            |p| &mut p.memo_binary,
            |p| p.nested(0, |p| p.binary_expression_uncached(min_prec)),
        )
    }

    fn binary_expression_uncached(&mut self, min_prec: u8) -> Option<Expression> {
        let mut left = self.left_expression()?;
        // Each operator absorbed in the loop nests `left` one level deeper without recursing.
        let mut chain = 0;
        while let Some(bop) = self.peek_binop().filter(|b| precedence(*b) >= min_prec) {
            chain += 1;
            if self.nested(chain, |_| Some(())).is_none() {
                return None;
            }
            let save = self.pos;
            self.pos += 1;
            // Left-associative: the right operand may only absorb strictly tighter operators.
            match self.binary_expression(precedence(bop) + 1) {
                Some(right) => {
                    left = Expression::BinaryOp(bop, Box::new(left), Box::new(right));
                }
                None => {
                    self.pos = save;
                    break;
                }
            }
        }
        Some(left)
    }

    fn left_expression(&mut self) -> Option<Expression> {
        if let Some(e) = self.opt(|p| p.uoperator()) {
            return Some(e);
        }
        if let Some(e) = self.opt(|p| p.method_call()) {
            return Some(e);
        }
        if let Some(e) = self.opt(|p| p.indexexpr()) {
            return Some(e);
        }
        self.base_expression()
    }

    fn base_expression(&mut self) -> Option<Expression> {
        let key = (self.pos, self.level);
        self.memoised(
            key,
            |p| &mut p.memo_base,
            // Not a nesting level of its own: every recursion back into `base_expression` passes
            // through `binary_expression` or `expression`, which count it.
            |p| p.base_expression_uncached(),
        )
    }

    fn base_expression_uncached(&mut self) -> Option<Expression> {
        if let Some(e) = self.opt(|p| p.pexpression()) {
            return Some(e);
        }
        if let Some(e) = self.opt(|p| p.funccall()) {
            return Some(e);
        }
        if let Some(e) = self.opt(|p| p.listexpr()) {
            return Some(e);
        }
        if let Some(e) = self.opt(|p| p.rawexpr()) {
            return Some(e);
        }
        self.variable().map(|v| Expression::Lookup(None, v))
    }

    fn pexpression(&mut self) -> Option<Expression> {
        self.operator('(')?;
        let e = self.innerexpression()?;
        self.operator(')')?;
        Some(e)
    }

    fn uoperator(&mut self) -> Option<Expression> {
        // len(expr)
        if let Some(e) = self.opt(|p| {
            p.reserved("len")?;
            p.operator('(')?;
            let e = p.expression()?;
            p.operator(')')?;
            Some(e)
        }) {
            return Some(Expression::UnaryOp(UOp::Len, Box::new(e)));
        }
        // -base
        if let Some(e) = self.opt(|p| {
            p.operator('-')?;
            p.base_expression()
        }) {
            return Some(Expression::UnaryOp(UOp::Minus, Box::new(e)));
        }
        // not inner
        if let Some(e) = self.opt(|p| {
            p.reserved("not")?;
            p.innerexpression()
        }) {
            return Some(Expression::UnaryOp(UOp::Not, Box::new(e)));
        }
        None
    }

    fn funccall(&mut self) -> Option<Expression> {
        if let Some(e) = self.opt(|p| p.paired()) {
            return Some(e);
        }
        // funcname '(' innerexpression kwargs ')' funcblock
        let fname = self.opt(|p| {
            let w = p.word()?;
            p.operator('(')?;
            Some(FuncName(w))
        })?;
        let arg = self.innerexpression()?;
        let kwargs = self.kwargs();
        self.operator(')')?;
        let block = self.opt(|p| p.funcblock());
        Some(Expression::FunctionCall(
            fname,
            Box::new(arg),
            kwargs,
            block,
        ))
    }

    fn funcblock(&mut self) -> Option<Block> {
        self.reserved("using")?;
        self.operator('|')?;
        let var = self.variable()?;
        self.operator('|')?;
        self.operator(':')?;
        let body = self.block()?;
        Some(Block {
            variable: var,
            body: Box::new(body),
        })
    }

    fn paired(&mut self) -> Option<Expression> {
        self.match_word("paired")?;
        self.operator('(')?;
        let first = self.innerexpression()?;
        self.operator(',')?;
        // pairedKwArgs: (second = expression) ++ kwargs ')'
        let second = self.expression()?;
        let mut kwargs = vec![(Variable("second".into()), second)];
        kwargs.extend(self.kwargs());
        self.operator(')')?;
        Some(Expression::FunctionCall(
            FuncName("paired".into()),
            Box::new(first),
            kwargs,
            None,
        ))
    }

    fn kwargs(&mut self) -> Vec<(Variable, Expression)> {
        let mut out = Vec::new();
        while let Some(kw) = self.opt(|p| {
            p.operator(',')?;
            p.kwarg()
        }) {
            out.push(kw);
        }
        out
    }

    fn kwarg(&mut self) -> Option<(Variable, Expression)> {
        let v = self.variable()?;
        self.operator('=')?;
        let e = self.innerexpression()?;
        Some((v, e))
    }

    fn assignment(&mut self) -> Option<Expression> {
        let v = self.variable()?;
        self.operator('=')?;
        let e = self.expression()?;
        Some(Expression::Assignment(v, Box::new(e)))
    }

    fn method_call(&mut self) -> Option<Expression> {
        let self_e = self.base_expression()?;
        self.operator('.')?;
        let met = MethodName(self.word()?);
        self.operator('(')?;
        // optional positional arg not followed by '='
        let arg = self.opt(|p| {
            let e = p.innerexpression()?;
            // notFollowedBy (operator '=')
            if matches!(
                p.peek(),
                Some(PosToken {
                    tok: Token::Operator('='),
                    ..
                })
            ) {
                None
            } else {
                Some(e)
            }
        });
        self.opt(|p| p.operator(','));
        let kws = self.sep_by(|p| p.kwarg(), ',');
        self.operator(')')?;
        Some(Expression::MethodCall(
            met,
            Box::new(self_e),
            arg.map(Box::new),
            kws,
        ))
    }

    fn indexexpr(&mut self) -> Option<Expression> {
        let base = self.base_expression()?;
        let ix = self.indexing()?;
        Some(Expression::IndexExpression(Box::new(base), ix))
    }

    fn indexing(&mut self) -> Option<Index> {
        // IndexTwo: '[' may_int ':' may_int ']'
        if let Some(ix) = self.opt(|p| {
            p.operator('[')?;
            let a = p.opt(|p| p.innerexpression());
            p.operator(':')?;
            let b = p.opt(|p| p.innerexpression());
            p.operator(']')?;
            Some(Index::Two(a.map(Box::new), b.map(Box::new)))
        }) {
            return Some(ix);
        }
        // IndexOne: '[' innerexpression ']'
        self.opt(|p| {
            p.operator('[')?;
            let e = p.innerexpression()?;
            p.operator(']')?;
            Some(Index::One(Box::new(e)))
        })
    }

    fn listexpr(&mut self) -> Option<Expression> {
        self.operator('[')?;
        let items = self.sep_end_by(|p| p.innerexpression(), ',');
        self.operator(']')?;
        Some(Expression::ListExpression(items))
    }

    fn conditional(&mut self) -> Option<Expression> {
        self.reserved("if")?;
        let if_level = self.level;
        let cond = self.innerexpression()?;
        self.operator(':')?;
        let then_b = self.block()?;
        let else_b = self.mayelse(if_level);
        Some(Expression::Condition(
            Box::new(cond),
            Box::new(then_b),
            Box::new(else_b),
        ))
    }

    /// An optional `else:` block for an `if` at indentation `if_level`. The `else` must be at the
    /// same indentation as its `if`, so that, in a nested `if`, it binds to the right one (as in
    /// Python). Inside a block, the `else` line starts with an `Indent` token; at the top level,
    /// it does not.
    fn mayelse(&mut self, if_level: usize) -> Expression {
        self.opt(|p| {
            if if_level > 0 && p.indentation()? != if_level {
                return None;
            }
            p.reserved("else")?;
            p.operator(':')?;
            p.block()
        })
        .unwrap_or_else(|| Expression::Sequence(Vec::new()))
    }

    fn block(&mut self) -> Option<Expression> {
        let opening_line = self.cur_line();
        self.eol()?;
        let level = match self.indentation() {
            Some(l) => l,
            None => {
                self.expect("an indented block");
                return None;
            }
        };
        if level <= self.level {
            self.unindented_blocks.insert(opening_line);
        }
        let outer_level = std::mem::replace(&mut self.level, level);
        let body = self.block_body(level);
        self.level = outer_level;
        Some(Expression::Sequence(body?))
    }

    fn block_body(&mut self, level: usize) -> Option<Vec<Expression>> {
        let first = self.expression()?;
        let mut body = vec![first];
        while let Some(e) = self.opt(|p| {
            let at = p.pos;
            let level2 = p.indentation()?;
            if level != level2 {
                // Only a deeper indentation is an error here: a shallower one ends the block.
                if level2 > level {
                    p.pos = at;
                    p.expect(format!("indentation of {level} spaces"));
                }
                return None;
            }
            p.expression()
        }) {
            body.push(e);
        }
        Some(body)
    }

    fn ngless_header(&mut self) -> Option<Header> {
        while self.eol().is_some() {}
        let version = self.opt(|p| {
            p.reserved("ngless")?;
            let v = p.string_const()?;
            p.eol()?;
            Some(v)
        })?;
        while self.eol().is_some() {}
        let mut modules = Vec::new();
        while let Some(m) = self.opt(|p| p.import_mod()) {
            modules.push(m);
            while self.eol().is_some() {}
        }
        Some(Header { version, modules })
    }

    /// The `import` lines of a script without a version declaration (allowed for an inline
    /// script). The version is left empty. Fails (consuming nothing) if there are no imports.
    fn imports_only_header(&mut self) -> Option<Header> {
        while self.eol().is_some() {}
        let mut modules = Vec::new();
        while let Some(m) = self.opt(|p| p.import_mod()) {
            modules.push(m);
            while self.eol().is_some() {}
        }
        if modules.is_empty() {
            None
        } else {
            Some(Header {
                version: String::new(),
                modules,
            })
        }
    }

    fn import_mod(&mut self) -> Option<ModInfo> {
        // local import "name" version "ver"
        if let Some(m) = self.opt(|p| {
            p.reserved("local")?;
            p.reserved("import")?;
            let name = p.string_const()?;
            p.match_word("version")?;
            let version = p.string_const()?;
            p.eol()?;
            Some(ModInfo::LocalImport { name, version })
        }) {
            return Some(m);
        }
        self.opt(|p| {
            p.reserved("import")?;
            let name = p.string_const()?;
            p.match_word("version")?;
            let version = p.string_const()?;
            p.eol()?;
            Some(ModInfo::Import { name, version })
        })
    }

    // --- generic combinators -------------------------------------------------

    fn sep_by<T>(&mut self, mut f: impl FnMut(&mut Self) -> Option<T>, sep: char) -> Vec<T> {
        let mut out = Vec::new();
        match self.opt(|p| f(p)) {
            Some(x) => out.push(x),
            None => return out,
        }
        while let Some(x) = self.opt(|p| {
            p.operator(sep)?;
            f(p)
        }) {
            out.push(x);
        }
        out
    }

    fn sep_end_by<T>(&mut self, mut f: impl FnMut(&mut Self) -> Option<T>, sep: char) -> Vec<T> {
        let mut out = Vec::new();
        loop {
            match self.opt(|p| f(p)) {
                Some(x) => out.push(x),
                None => break,
            }
            if self.opt(|p| p.operator(sep)).is_none() {
                break;
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Parse just the body, returning the expressions (mirrors `parseBody`).
    fn parse_body(s: &str) -> Vec<Expression> {
        let toks = tokenize("test", s).unwrap();
        let cleaned = cleanup_indents(&toks);
        let mut p = Parser::new(cleaned);
        p.nglbody().unwrap().into_iter().map(|(_, e)| e).collect()
    }

    fn lookup(v: &str) -> Expression {
        Expression::Lookup(None, Variable(v.into()))
    }

    #[test]
    fn parse_symbol() {
        assert_eq!(
            parse_body("{symbol}"),
            vec![Expression::ConstSymbol("symbol".into())]
        );
    }

    #[test]
    fn parse_fastq() {
        assert_eq!(
            parse_body("fastq(\"input.fq\")"),
            vec![Expression::FunctionCall(
                FuncName("fastq".into()),
                Box::new(Expression::ConstStr("input.fq".into())),
                vec![],
                None
            )]
        );
    }

    #[test]
    fn parse_paired() {
        assert_eq!(
            parse_body("paired(\"input.fq\", \"pair.fq\")"),
            vec![Expression::FunctionCall(
                FuncName("paired".into()),
                Box::new(Expression::ConstStr("input.fq".into())),
                vec![(
                    Variable("second".into()),
                    Expression::ConstStr("pair.fq".into())
                )],
                None
            )]
        );
    }

    #[test]
    fn parse_count() {
        assert_eq!(
            parse_body("count(annotated, count={gene})"),
            vec![Expression::FunctionCall(
                FuncName("count".into()),
                Box::new(lookup("annotated")),
                vec![(
                    Variable("count".into()),
                    Expression::ConstSymbol("gene".into())
                )],
                None
            )]
        );
    }

    #[test]
    fn parse_count_mult_counts() {
        assert_eq!(
            parse_body("count(annotated, count=[{gene},{cds}])"),
            vec![Expression::FunctionCall(
                FuncName("count".into()),
                Box::new(lookup("annotated")),
                vec![(
                    Variable("count".into()),
                    Expression::ListExpression(vec![
                        Expression::ConstSymbol("gene".into()),
                        Expression::ConstSymbol("cds".into())
                    ])
                )],
                None
            )]
        );
    }

    #[test]
    fn parse_assignment() {
        assert_eq!(
            parse_body("reads = \"something\""),
            vec![Expression::Assignment(
                Variable("reads".into()),
                Box::new(Expression::ConstStr("something".into()))
            )]
        );
    }

    #[test]
    fn parse_sequence() {
        let a = Expression::Assignment(
            Variable("reads".into()),
            Box::new(Expression::ConstStr("something".into())),
        );
        assert_eq!(
            parse_body("reads = 'something'\nreads = 'something'"),
            vec![a.clone(), a]
        );
    }

    #[test]
    fn parse_num_hex() {
        assert_eq!(
            parse_body("a = 0x10"),
            vec![Expression::Assignment(
                Variable("a".into()),
                Box::new(Expression::ConstInt(16))
            )]
        );
    }

    #[test]
    fn parse_double() {
        assert_eq!(
            parse_body("d = 1.2"),
            vec![Expression::Assignment(
                Variable("d".into()),
                Box::new(Expression::ConstDouble(1.2))
            )]
        );
    }

    #[test]
    fn parse_bool() {
        assert_eq!(
            parse_body("a = true"),
            vec![Expression::Assignment(
                Variable("a".into()),
                Box::new(Expression::ConstBool(true))
            )]
        );
    }

    #[test]
    fn parse_if_else() {
        assert_eq!(
            parse_body("if true:\n 0\n 1\nelse:\n 2\n"),
            vec![Expression::Condition(
                Box::new(Expression::ConstBool(true)),
                Box::new(Expression::Sequence(vec![
                    Expression::ConstInt(0),
                    Expression::ConstInt(1)
                ])),
                Box::new(Expression::Sequence(vec![Expression::ConstInt(2)]))
            )]
        );
    }

    #[test]
    fn parse_if() {
        assert_eq!(
            parse_body("if true:\n 0\n 1\n"),
            vec![Expression::Condition(
                Box::new(Expression::ConstBool(true)),
                Box::new(Expression::Sequence(vec![
                    Expression::ConstInt(0),
                    Expression::ConstInt(1)
                ])),
                Box::new(Expression::Sequence(vec![]))
            )]
        );
    }

    fn cond(c: bool, t: Vec<Expression>, f: Vec<Expression>) -> Expression {
        Expression::Condition(
            Box::new(Expression::ConstBool(c)),
            Box::new(Expression::Sequence(t)),
            Box::new(Expression::Sequence(f)),
        )
    }

    /// An `else` binds to the `if` at the same indentation (as in Python).
    #[test]
    fn parse_nested_if_else() {
        use Expression::ConstInt as I;
        // The `else` belongs to the outer `if` (it used to be attached to the inner one).
        assert_eq!(
            parse_body("if true:\n    if false:\n        0\nelse:\n    1\n"),
            vec![cond(
                true,
                vec![cond(false, vec![I(0)], vec![])],
                vec![I(1)]
            )]
        );
        // An inner `if`/`else` (it used to be a parse error).
        assert_eq!(
            parse_body("if true:\n    if false:\n        0\n    else:\n        1\n    2\n3\n"),
            vec![
                cond(
                    true,
                    vec![cond(false, vec![I(0)], vec![I(1)]), I(2)],
                    vec![]
                ),
                I(3)
            ]
        );
        // Both at once, with the inner `if` in the outer `else`.
        assert_eq!(
            parse_body("if true:\n    0\nelse:\n    if false:\n        1\n    else:\n        2\n"),
            vec![cond(
                true,
                vec![I(0)],
                vec![cond(false, vec![I(1)], vec![I(2)])]
            )]
        );
    }

    #[test]
    fn parse_if_end() {
        assert_eq!(
            parse_body("if true:\n 0\n 1\n2\n"),
            vec![
                Expression::Condition(
                    Box::new(Expression::ConstBool(true)),
                    Box::new(Expression::Sequence(vec![
                        Expression::ConstInt(0),
                        Expression::ConstInt(1)
                    ])),
                    Box::new(Expression::Sequence(vec![]))
                ),
                Expression::ConstInt(2)
            ]
        );
    }

    #[test]
    fn inline_script_imports_without_version() {
        let src = "import \"samtools\" version \"1.7\"\nx = 1\n";
        let script = parse_ngless("inline", false, src).unwrap();
        assert_eq!(
            script.header,
            Some(Header {
                version: String::new(),
                modules: vec![ModInfo::Import {
                    name: "samtools".into(),
                    version: "1.7".into(),
                }],
            })
        );
        assert_eq!(script.body.len(), 1);
        // Without imports, an inline script has no header.
        assert_eq!(
            parse_ngless("inline", false, "x = 1\n").unwrap().header,
            None
        );
        // A script file must still declare the version.
        assert!(parse_ngless("test.ngl", true, src).is_err());
    }

    #[test]
    fn parse_ngless_header() {
        assert_eq!(
            parse_ngless("test", true, "ngless '0.0'\n").unwrap(),
            Script {
                header: Some(Header {
                    version: "0.0".into(),
                    modules: vec![]
                }),
                body: vec![]
            }
        );
    }

    #[test]
    fn parse_import() {
        assert_eq!(
            parse_ngless(
                "test",
                true,
                "ngless '0.0'\nimport 'testing' version '3.2-x'\n"
            )
            .unwrap(),
            Script {
                header: Some(Header {
                    version: "0.0".into(),
                    modules: vec![ModInfo::Import {
                        name: "testing".into(),
                        version: "3.2-x".into()
                    }]
                }),
                body: vec![]
            }
        );
    }

    #[test]
    fn parse_comment_before_import() {
        let src = "\nngless \"0.0\"\n# This should not fail\nimport \"parallel\" version \"0.0\"\n\n# This should not fail either\nsample = lock1(readlines('input.txt'))\ninput = fastq(sample)\n";
        assert!(parse_ngless("test", true, src).is_ok());
    }

    #[test]
    fn parse_empty_line_before_import() {
        let src = "\nngless \"0.0\"\n\nimport \"parallel\" version \"0.0\"\n\nsample = lock1(readlines('input.txt'))\ninput = fastq(sample)\n";
        assert!(parse_ngless("test", true, src).is_ok());
    }

    // index expressions
    fn parse_one(s: &str) -> Expression {
        parse_body(s).into_iter().next().unwrap()
    }

    #[test]
    fn parse_list() {
        assert_eq!(
            parse_one("[a,b]"),
            Expression::ListExpression(vec![lookup("a"), lookup("b")])
        );
    }

    #[test]
    fn parse_indexexpr_two() {
        let j1 = || Some(Box::new(Expression::ConstInt(1)));
        assert_eq!(
            parse_one("read[1:1]"),
            Expression::IndexExpression(Box::new(lookup("read")), Index::Two(j1(), j1()))
        );
        assert_eq!(
            parse_one("read[1:]"),
            Expression::IndexExpression(Box::new(lookup("read")), Index::Two(j1(), None))
        );
        assert_eq!(
            parse_one("read[:1]"),
            Expression::IndexExpression(Box::new(lookup("read")), Index::Two(None, j1()))
        );
        assert_eq!(
            parse_one("read[:]"),
            Expression::IndexExpression(Box::new(lookup("read")), Index::Two(None, None))
        );
    }

    #[test]
    fn parse_indexexpr_one() {
        assert_eq!(
            parse_one("read[1]"),
            Expression::IndexExpression(
                Box::new(lookup("read")),
                Index::One(Box::new(Expression::ConstInt(1)))
            )
        );
        assert_eq!(
            parse_one("read[var]"),
            Expression::IndexExpression(
                Box::new(lookup("read")),
                Index::One(Box::new(lookup("var")))
            )
        );
    }

    #[test]
    fn parse_kwargs() {
        assert_eq!(
            parse_body("unique(reads,maxCopies=2)\n"),
            vec![Expression::FunctionCall(
                FuncName("unique".into()),
                Box::new(lookup("reads")),
                vec![(Variable("maxCopies".into()), Expression::ConstInt(2))],
                None
            )]
        );
    }

    #[test]
    fn parse_double_colon() {
        assert_eq!(
            parse_body("module::function(arg)\n"),
            vec![Expression::FunctionCall(
                FuncName("module::function".into()),
                Box::new(lookup("arg")),
                vec![],
                None
            )]
        );
    }

    #[test]
    fn parse_methods_kwargs_only() {
        assert_eq!(
            parse_body("sf.filter(min_identity_pc=90)\n"),
            vec![Expression::MethodCall(
                MethodName("filter".into()),
                Box::new(lookup("sf")),
                None,
                vec![(Variable("min_identity_pc".into()), Expression::ConstInt(90))]
            )]
        );
    }

    // cleanup_indents unit tests
    fn tokcleanup(ts: Vec<Token>) -> Vec<Token> {
        let pts: Vec<PosToken> = ts
            .into_iter()
            .map(|t| PosToken {
                line: 0,
                col: 0,
                tok: t,
            })
            .collect();
        cleanup_indents(&pts).into_iter().map(|p| p.tok).collect()
    }

    #[test]
    fn cleanup_indents_cases() {
        assert_eq!(tokcleanup(vec![Token::Indent(1)]), vec![]);
        assert_eq!(tokcleanup(vec![Token::NewLine]), vec![Token::NewLine]);
        assert_eq!(
            tokcleanup(vec![Token::Indent(1), Token::NewLine]),
            vec![Token::NewLine]
        );
        assert_eq!(
            tokcleanup(vec![
                Token::Operator('('),
                Token::NewLine,
                Token::Indent(2),
                Token::Operator(')')
            ]),
            vec![Token::Operator('('), Token::Operator(')')]
        );
    }

    #[test]
    fn cleanup_indents_inside_brackets() {
        let toks = vec![
            Token::Word("write".into()),
            Token::Operator('('),
            Token::Word("A".into()),
            Token::Operator(','),
            Token::NewLine,
            Token::Indent(16),
            Token::NewLine,
            Token::Indent(16),
            Token::Word("format".into()),
            Token::Operator('='),
            Token::Expr(Expression::ConstSymbol("csv".into())),
            Token::Operator(')'),
            Token::NewLine,
        ];
        let expected = vec![
            Token::Word("write".into()),
            Token::Operator('('),
            Token::Word("A".into()),
            Token::Operator(','),
            Token::Word("format".into()),
            Token::Operator('='),
            Token::Expr(Expression::ConstSymbol("csv".into())),
            Token::Operator(')'),
            Token::NewLine,
        ];
        assert_eq!(tokcleanup(toks), expected);
    }

    // --- binary minus --------------------------------------------------------

    fn int(n: i64) -> Expression {
        Expression::ConstInt(n)
    }

    fn sub(a: Expression, b: Expression) -> Expression {
        Expression::BinaryOp(BOp::Sub, Box::new(a), Box::new(b))
    }

    fn neg(e: Expression) -> Expression {
        Expression::UnaryOp(UOp::Minus, Box::new(e))
    }

    #[test]
    fn parse_binary_minus() {
        assert_eq!(parse_body("5 - 3"), vec![sub(int(5), int(3))]);
        assert_eq!(parse_body("a - b"), vec![sub(lookup("a"), lookup("b"))]);
    }

    /// The regression this was added for: `x = 5 - 3` used to parse as `x = 5` followed by a
    /// separate top-level `-3`.
    #[test]
    fn parse_assignment_with_subtraction() {
        assert_eq!(
            parse_body("x = 5 - 3"),
            vec![Expression::Assignment(
                Variable("x".into()),
                Box::new(sub(int(5), int(3)))
            )]
        );
    }

    /// Unary minus still wins wherever there is no left operand to subtract from.
    #[test]
    fn parse_unary_minus_still_works() {
        assert_eq!(parse_body("-3"), vec![neg(int(3))]);
        assert_eq!(
            parse_body("x = -3"),
            vec![Expression::Assignment(
                Variable("x".into()),
                Box::new(neg(int(3)))
            )]
        );
        assert_eq!(
            parse_body("f(-3)"),
            vec![Expression::FunctionCall(
                FuncName("f".into()),
                Box::new(neg(int(3))),
                vec![],
                None
            )]
        );
        assert_eq!(parse_body("5 - -3"), vec![sub(int(5), neg(int(3)))]);
    }

    /// `binop` never crosses a newline, so consecutive statements are not glued together by a
    /// leading unary minus on the second one.
    #[test]
    fn parse_minus_does_not_cross_newline() {
        assert_eq!(
            parse_body("x = 5\n-3"),
            vec![
                Expression::Assignment(Variable("x".into()), Box::new(int(5))),
                neg(int(3)),
            ]
        );
    }

    fn add(a: Expression, b: Expression) -> Expression {
        Expression::BinaryOp(BOp::Add, Box::new(a), Box::new(b))
    }

    fn mul(a: Expression, b: Expression) -> Expression {
        Expression::BinaryOp(BOp::Mul, Box::new(a), Box::new(b))
    }

    fn bop(op: BOp, a: Expression, b: Expression) -> Expression {
        Expression::BinaryOp(op, Box::new(a), Box::new(b))
    }

    /// Operators of equal precedence group to the left, as in Python.
    #[test]
    fn parse_left_associativity() {
        assert_eq!(
            parse_body("10 - 4 - 3"),
            vec![sub(sub(int(10), int(4)), int(3))]
        );
        assert_eq!(
            parse_body("1 - 2 + 3"),
            vec![add(sub(int(1), int(2)), int(3))]
        );
        assert_eq!(
            parse_body("2 * 3 * 4"),
            vec![mul(mul(int(2), int(3)), int(4))]
        );
        // `</>` sits at the same level as `+`.
        assert_eq!(
            parse_body("a </> b + c"),
            vec![add(
                bop(BOp::PathAppend, lookup("a"), lookup("b")),
                lookup("c")
            )]
        );
    }

    /// `*` binds tighter than `+`/`-`, which bind tighter than the comparisons.
    #[test]
    fn parse_precedence() {
        assert_eq!(
            parse_body("1 + 2 * 3"),
            vec![add(int(1), mul(int(2), int(3)))]
        );
        assert_eq!(
            parse_body("2 * 3 + 1"),
            vec![add(mul(int(2), int(3)), int(1))]
        );
        assert_eq!(
            parse_body("20 - 2 * 3"),
            vec![sub(int(20), mul(int(2), int(3)))]
        );
        assert_eq!(
            parse_body("5 - 3 < 3"),
            vec![bop(BOp::LT, sub(int(5), int(3)), int(3))]
        );
        assert_eq!(
            parse_body("a == b + 1"),
            vec![bop(BOp::EQ, lookup("a"), add(lookup("b"), int(1)))]
        );
        // Parentheses still override precedence.
        assert_eq!(
            parse_body("(1 + 2) * 3"),
            vec![mul(add(int(1), int(2)), int(3))]
        );
    }

    /// `not` binds looser than the binary operators, as in Python.
    #[test]
    fn parse_not_binds_loosest() {
        assert_eq!(
            parse_body("not a + 1 == b"),
            vec![Expression::UnaryOp(
                UOp::Not,
                Box::new(bop(BOp::EQ, add(lookup("a"), int(1)), lookup("b")))
            )]
        );
    }

    fn nested_too_deeply(r: NgResult<Script>) -> bool {
        matches!(r, Err(e) if e.message.contains("nested too deeply"))
    }

    #[test]
    fn nested_brackets_parse_in_linear_time() {
        // Backtracking used to make this exponential (~3x per bracket: 18 took 20 seconds).
        let src = format!("x = map{}\n", "[".repeat(60));
        assert!(parse_ngless("test", false, &src).is_err());
        let src = format!("x = a{}1{}\n", "[b".repeat(60), "]".repeat(60));
        assert!(parse_ngless("test", false, &src).is_ok());
    }

    #[test]
    fn nesting_up_to_the_limit_parses() {
        let n = MAX_NESTING - 10;
        let src = format!("x = {}1{}\n", "(".repeat(n), ")".repeat(n));
        assert_eq!(
            parse_one(&src),
            Expression::Assignment(Variable("x".into()), Box::new(int(1)))
        );
        let src = format!("x = {}1{}\n", "[".repeat(n), "]".repeat(n));
        assert!(parse_ngless("test", false, &src).is_ok());
        let src = format!("x = 1{}\n", " + 1".repeat(n));
        assert!(parse_ngless("test", false, &src).is_ok());
    }

    #[test]
    fn nesting_beyond_the_limit_is_an_error() {
        for n in [MAX_NESTING + 1, 100_000] {
            let parens = format!("x = {}1{}\n", "(".repeat(n), ")".repeat(n));
            let lists = format!("x = {}1{}\n", "[".repeat(n), "]".repeat(n));
            let nots = format!("x = {}True\n", "not ".repeat(n));
            let chain = format!("x = 1{}\n", " + 1".repeat(n));
            let unclosed = format!("x = {}\n", "(".repeat(n));
            for src in [parens, lists, nots, chain, unclosed] {
                assert!(nested_too_deeply(parse_ngless("test", false, &src)));
            }
        }
        let mut ifs = String::new();
        for i in 0..MAX_NESTING + 1 {
            ifs.push_str(&format!("{}if True:\n", " ".repeat(i)));
        }
        ifs.push_str(&format!("{}x = 1\n", " ".repeat(MAX_NESTING + 1)));
        assert!(nested_too_deeply(parse_ngless("test", false, &ifs)));
    }

    fn parse_error(src: &str) -> String {
        parse_ngless("test.ngl", true, src).unwrap_err().message
    }

    #[test]
    fn parse_errors_give_the_position_of_the_mistake() {
        // A missing ':' is reported where it was expected, not at the start of the statement.
        let e = parse_error("ngless \"1.7\"\nx = preprocess(y) using |r|\n    r = r\n");
        assert!(
            e.contains("(line 2, column 28): unexpected end of line (expected ':')"),
            "{e}"
        );
        // An unclosed parenthesis is reported at the token that follows it.
        let e = parse_error("ngless \"1.7\"\nx = fastq(\"a.fq\"\nwrite(x, ofile=\"o.fq\")\n");
        assert!(e.contains("(line 3, column 1): unexpected 'write'"), "{e}");
        // No Rust debug output.
        assert!(!e.contains("Some("), "{e}");
        // The offending line is quoted, with a caret under the column.
        assert!(e.contains("\n    write(x, ofile=\"o.fq\")\n    ^"), "{e}");
    }

    #[test]
    fn parse_errors_give_hints_for_common_mistakes() {
        let e = parse_error("ngless \"1.7\"\nif 1 = 2:\n    x = 1\n");
        assert!(e.contains("use `==`"), "{e}");
        let e = parse_error("ngless \"1.7\"\nif 1 == 2:\n    x = 1\nelif 2 == 3:\n    x = 2\n");
        assert!(e.contains("no `elif`"), "{e}");
        let e = parse_error("ngless \"1.7\"\nARGV = 1\n");
        assert!(e.contains("`ARGV` is a built-in constant"), "{e}");
        let e = parse_error("ngless \"1.7\"\nif True:\n    x = 1\n      y = 2\n");
        assert!(
            e.contains("(line 4, column 1): unexpected indentation (6 spaces)"),
            "{e}"
        );
    }

    #[test]
    fn missing_or_malformed_version_header() {
        let e = parse_error("x = 1\n");
        assert!(e.contains("test.ngl' (line 1, column 1)"), "{e}");
        assert!(e.contains("ngless \"1.7\""), "{e}");
        let e = parse_error("ngless 1.6\nx = 1\n");
        assert!(e.contains("the version must be a quoted string"), "{e}");
    }

    #[test]
    fn unindented_block_body_still_parses() {
        // Accepted (with a warning) for backwards compatibility.
        let src = "ngless \"1.7\"\nx = preprocess(y) using |r|:\n    if len(r) < 5:\n    discard\n";
        assert!(parse_ngless("test", true, src).is_ok());
    }
}
