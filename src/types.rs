//! Type inference and checking, mirroring `NGLess/Types.hs`.
//!
//! Inference runs top-to-bottom, building a variable type map. Two error classes exist, as in
//! the original: recoverable errors are accumulated (and reported together at the end), while
//! `cannot_continue` aborts immediately. If any error was produced, `checktypes` fails;
//! otherwise every `Lookup` node is annotated with its inferred type.

use std::collections::{HashMap, HashSet};

use crate::ast::*;
use crate::errors::{NgError, NgResult};
use crate::modules::{builtin_functions, builtin_methods, Function, MethodInfo};

/// Signals an immediate abort of type checking (`cannotContinue`).
struct Abort;
type TR<T> = Result<T, Abort>;

struct TypeChecker {
    line: i64,
    tmap: HashMap<String, NGLType>,
    /// Every variable that has been assigned (or bound as a block variable), regardless of whether
    /// a type could be inferred for it. Used to tell a genuinely undefined variable apart from one
    /// whose assignment failed (which already produced its own error), so the "Could not find
    /// variable" suggestion only fires for the former.
    defined: HashSet<String>,
    /// Variables that are *definitely* assigned at the current point: like `defined`, but an
    /// assignment inside an `if` branch only counts after the `if` when every branch makes it.
    /// A use of a name in `defined` but not in `assigned` may fail at runtime (if the branch
    /// that assigns it is not taken), so it gets a warning.
    assigned: HashSet<String>,
    /// Variables already warned about as possibly unassigned (each is reported once).
    warned_unassigned: HashSet<String>,
    functions: Vec<Function>,
    methods: Vec<MethodInfo>,
    /// Module constants (name -> type). Empty for the builtin module.
    constants: Vec<(String, NGLType)>,
    errors: Vec<String>,
    /// Non-fatal diagnostics, as `(line, message)`.
    warnings: Vec<(usize, String)>,
}

/// Type-check a script against the builtin module for the given language version. On success
/// returns the script with all `Lookup` nodes annotated with their inferred types. Warnings (e.g.,
/// a variable that may be used before it is assigned) are printed via `output::warn`.
pub fn checktypes(
    script: &Script,
    extra_funcs: &[Function],
    constants: &[(String, NGLType)],
) -> NgResult<Script> {
    let (typed, warnings) = checktypes_with_warnings(script, extra_funcs, constants)?;
    for (lno, w) in warnings {
        crate::output::warn(lno, &w);
    }
    Ok(typed)
}

/// As `checktypes`, but returns the warnings instead of printing them.
pub fn checktypes_with_warnings(
    script: &Script,
    extra_funcs: &[Function],
    constants: &[(String, NGLType)],
) -> NgResult<(Script, Vec<(usize, String)>)> {
    let mut functions = builtin_functions();
    functions.extend_from_slice(extra_funcs);
    let mut tc = TypeChecker {
        line: 0,
        tmap: HashMap::new(),
        defined: HashSet::new(),
        assigned: HashSet::new(),
        warned_unassigned: HashSet::new(),
        functions,
        methods: builtin_methods(),
        constants: constants.to_vec(),
        errors: Vec::new(),
        warnings: Vec::new(),
    };
    let _ = tc.infer_script(&script.body);
    if !tc.errors.is_empty() {
        return Err(NgError::script(tc.errors.join("\n")));
    }
    let body = tc.add_types(&script.body)?;
    Ok((
        Script {
            header: script.header.clone(),
            body,
        },
        tc.warnings,
    ))
}

/// Whether `e` reads any of the variables in `vars`.
fn mentions_any(e: &Expression, vars: &HashSet<String>) -> bool {
    if vars.is_empty() {
        return false;
    }
    let m = |x: &Expression| mentions_any(x, vars);
    let kw = |kws: &[(Variable, Expression)]| kws.iter().any(|(_, x)| m(x));
    match e {
        Expression::Lookup(_, Variable(v)) => vars.contains(v),
        Expression::ListExpression(es) | Expression::Sequence(es) => es.iter().any(m),
        Expression::UnaryOp(_, a) | Expression::Assignment(_, a) => m(a),
        Expression::BinaryOp(_, a, b) => m(a) || m(b),
        Expression::Condition(c, t, f) => m(c) || m(t) || m(f),
        Expression::IndexExpression(a, Index::One(i)) => m(a) || m(i),
        Expression::IndexExpression(a, Index::Two(i, j)) => {
            m(a) || i.as_deref().is_some_and(m) || j.as_deref().is_some_and(m)
        }
        Expression::FunctionCall(_, arg, kws, block) => {
            m(arg) || kw(kws) || block.as_ref().is_some_and(|b| m(&b.body))
        }
        Expression::MethodCall(_, obj, arg, kws) => {
            m(obj) || arg.as_deref().is_some_and(m) || kw(kws)
        }
        _ => false,
    }
}

impl TypeChecker {
    fn error_in_line(&mut self, e: impl Into<String>) {
        let line = self.line;
        self.errors.push(format!(
            "Error in type-checking (line {line}): {}",
            e.into()
        ));
    }

    /// Give up on the current statement (the error has been reported); checking resumes with the
    /// next one (see [`Self::infer_script`]).
    fn cannot_continue(&mut self) -> Abort {
        Abort
    }

    // --- inference -----------------------------------------------------------

    /// Check each top-level statement. A statement that cannot be checked (e.g., it calls an
    /// unknown function) does not stop the others from being checked, so that all independent
    /// errors are reported at once. The variable it assigns has an unknown type, though, so any
    /// later statement that uses it is skipped, rather than reported as a (spurious) second error.
    fn infer_script(&mut self, exprs: &[(usize, Expression)]) -> TR<()> {
        let mut poisoned: HashSet<String> = HashSet::new();
        for (lno, e) in exprs {
            self.line = *lno as i64;
            let skip = mentions_any(e, &poisoned);
            if skip || self.infer(e).is_err() {
                if let Expression::Assignment(Variable(v), _) = e {
                    poisoned.insert(v.clone());
                    self.defined.insert(v.clone());
                    self.assigned.insert(v.clone());
                }
            }
        }
        Ok(())
    }

    fn infer(&mut self, e: &Expression) -> TR<()> {
        match e {
            Expression::Sequence(es) => {
                for e in es {
                    self.infer(e)?;
                }
                Ok(())
            }
            Expression::Assignment(Variable(v), expr) => {
                let ltype = self.env_lookup(None, v)?;
                let n_errors = self.errors.len();
                let mrtype = self.ngl_type_of(expr)?;
                // An error in the right-hand side usually makes its type wrong or unknown too:
                // reporting that as well would only repeat the same mistake.
                let rhs_failed = self.errors.len() > n_errors;
                if !rhs_failed {
                    self.check_assignment(ltype, mrtype.clone());
                }
                // Mark the name defined even when the RHS type is unknown, so later uses are not
                // also flagged as "undefined variable" on top of the right-hand-side error below.
                self.defined.insert(v.clone());
                self.assigned.insert(v.clone());
                match mrtype {
                    None => {
                        if !rhs_failed {
                            self.error_in_line(format!(
                                "Cannot infer the type of the value assigned to `{v}`"
                            ));
                        }
                        Ok(())
                    }
                    Some(rtype) => {
                        self.env_insert(v, rtype);
                        Ok(())
                    }
                }
            }
            Expression::Condition(c, te, fe) => {
                self.check_bool(c)?;
                // Definite assignment: after the `if`, a variable is assigned only if both
                // branches assign it (there are no loops, so intersecting the branches suffices).
                let before = self.assigned.clone();
                self.infer(te)?;
                let after_true = std::mem::replace(&mut self.assigned, before);
                self.infer(fe)?;
                self.assigned.retain(|v| after_true.contains(v));
                Ok(())
            }
            _ => self.ngl_type_of(e).map(|_| ()),
        }
    }

    fn infer_block(&mut self, f: &FuncName, block: &Option<Block>) -> TR<()> {
        let block = match block {
            None => return Ok(()),
            Some(b) => b,
        };
        let btype = match f.0.as_str() {
            "preprocess" => NGLType::Read,
            "select" => NGLType::MappedRead,
            other => {
                self.error_in_line(format!("Function '{other}' does not accept blocks"));
                return Err(self.cannot_continue());
            }
        };
        self.env_insert(&block.variable.0, btype);
        self.infer(&block.body)
    }

    // --- environment ---------------------------------------------------------

    fn env_lookup(&mut self, mt: Option<NGLType>, v: &str) -> TR<Option<NGLType>> {
        let found = self.env_lookup_inner(v)?;
        match mt {
            None => Ok(found),
            Some(t) => match found {
                None => Ok(Some(t)),
                Some(t2) => {
                    if t == t2 {
                        Ok(Some(t))
                    } else {
                        self.error_in_line(format!(
                            "Incompatible types detected for variable '{v}': previously assigned to type {t}, now being detected as {t2}"
                        ));
                        Ok(Some(t))
                    }
                }
            },
        }
    }

    fn env_lookup_inner(&mut self, v: &str) -> TR<Option<NGLType>> {
        if let Some(t) = self.constant_lookup(v)? {
            return Ok(Some(t));
        }
        Ok(self.tmap.get(v).cloned())
    }

    fn constant_lookup(&mut self, v: &str) -> TR<Option<NGLType>> {
        let matches: Vec<&(String, NGLType)> =
            self.constants.iter().filter(|(n, _)| n == v).collect();
        match matches.as_slice() {
            [] => Ok(None),
            [(_, t)] => Ok(Some(t.clone())),
            _ => {
                self.error_in_line(format!("Multiple matches for constant: {v}"));
                Err(self.cannot_continue())
            }
        }
    }

    fn env_insert(&mut self, v: &str, t: NGLType) {
        self.tmap.insert(v.to_string(), t);
        self.defined.insert(v.to_string());
        self.assigned.insert(v.to_string());
    }

    fn check_assignment(&mut self, a: Option<NGLType>, b: Option<NGLType>) {
        if b == Some(NGLType::Void) {
            self.error_in_line("Assigning void value to variable");
            return;
        }
        if a.is_none() {
            return;
        }
        if a != b {
            self.error_in_line(format!(
                "Assigning a value of type {} to a variable that has type {}",
                type_name(&b),
                type_name(&a)
            ));
        }
    }

    // --- the core: nglTypeOf -------------------------------------------------

    fn ngl_type_of(&mut self, e: &Expression) -> TR<Option<NGLType>> {
        use NGLType::*;
        match e {
            Expression::FunctionCall(f, arg, args, b) => {
                self.infer_block(f, b)?;
                self.check_func_kwargs(f, args)?;
                self.check_func_unnamed(f, arg)
            }
            Expression::MethodCall(m, self_e, arg, args) => {
                self.check_method_call(m, self_e, arg.as_deref(), args)
            }
            Expression::Lookup(mt, Variable(v)) => {
                let t = self.env_lookup(mt.clone(), v)?;
                // A `None` type for a variable that was never assigned means it is genuinely
                // undefined: report it clearly (with a suggestion) instead of letting the caller
                // emit a generic "could not infer type of argument".
                if t.is_none() && !self.defined.contains(v) {
                    let mut names: Vec<std::string::String> =
                        self.defined.iter().cloned().collect();
                    names.extend(self.constants.iter().map(|(n, _)| n.clone()));
                    names.extend(BUILTIN_CONSTANTS.iter().map(|s| s.to_string()));
                    names.sort();
                    names.dedup();
                    let msg = crate::suggestion::suggestion_message(v, &names);
                    let sep = if msg.is_empty() { "" } else { " " };
                    self.error_in_line(format!("Could not find variable `{v}`.{sep}{msg}"));
                    return Err(self.cannot_continue());
                }
                if self.defined.contains(v)
                    && !self.assigned.contains(v)
                    && self.warned_unassigned.insert(v.clone())
                {
                    self.warnings.push((
                        self.line.max(0) as usize,
                        format!(
                            "Variable `{v}` may be used before it is assigned: it is only assigned \
                             in some branches of an `if`. If no assigning branch runs, the script \
                             will fail here."
                        ),
                    ));
                }
                Ok(t)
            }
            Expression::BuiltinConstant(Variable(v)) => Ok(type_of_constant(v)),
            Expression::ConstStr(_) => Ok(Some(String)),
            Expression::ConstInt(_) => Ok(Some(Integer)),
            Expression::ConstDouble(_) => Ok(Some(Double)),
            Expression::ConstBool(_) => Ok(Some(Bool)),
            Expression::ConstSymbol(_) => Ok(Some(Symbol)),
            Expression::ListExpression(_) => match self.check_indexable(e)? {
                None => Ok(None),
                Some(t) => Ok(Some(List(Box::new(t)))),
            },
            Expression::Continue => Ok(None),
            Expression::Discard => Ok(None),
            Expression::Assignment(_, expr) => self.ngl_type_of(expr),
            Expression::UnaryOp(uop, expr) => self.check_uop(*uop, expr),
            Expression::BinaryOp(bop, a, b) => self.check_bop(*bop, a, b),
            Expression::IndexExpression(expr, index) => self.check_index(expr, index),
            // These should never reach nglTypeOf. `Optimized` is generated only by post-typecheck
            // transforms, so it never appears during type inference.
            Expression::Condition(..) | Expression::Sequence(_) | Expression::Optimized(_) => {
                Ok(None)
            }
        }
    }

    fn check_uop(&mut self, uop: UOp, e: &Expression) -> TR<Option<NGLType>> {
        match uop {
            UOp::Len => {
                self.check_indexable(e)?;
                Ok(Some(NGLType::Integer))
            }
            UOp::Minus => self.check_num(e),
            UOp::Not => self.check_bool(e),
        }
    }

    fn check_bop(&mut self, bop: BOp, a: &Expression, b: &Expression) -> TR<Option<NGLType>> {
        use NGLType::*;
        // Each operand's type is inferred exactly once. `ngl_type_of` walks the whole
        // subexpression, so testing an operand against several candidate types by calling it again
        // (as a chain of `soft_check_pair`s does) costs another full traversal each time, which is
        // exponential in the depth of an operator chain like `a + b + c + ...`.
        let ta = self.ngl_type_of(a)?;
        let tb = self.ngl_type_of(b)?;
        match bop {
            BOp::Add => {
                // `+` is both numeric addition and string concatenation.
                if ta.as_ref() == Some(&String) && tb.as_ref() == Some(&String) {
                    return Ok(Some(String));
                }
                let names = (type_name(&ta), type_name(&tb));
                let t = num_pair_result(ta, tb);
                if t.is_none() {
                    self.error_in_line(format!(
                        "Addition operator (+) must be applied to two strings or two numbers, but \
                         `{a} + {b}` adds a value of type {} to one of type {}{}",
                        names.0,
                        names.1,
                        match (names.0.as_str(), names.1.as_str()) {
                            ("String", "Integer" | "Double") | ("Integer" | "Double", "String") => {
                                " (convert the number with `.to_string()` to concatenate them)"
                            }
                            _ => "",
                        }
                    ));
                }
                Ok(t)
            }
            BOp::Sub | BOp::Mul => {
                let ta = self.require_num(ta, a);
                let tb = self.require_num(tb, b);
                Ok(num_pair_result(ta, tb))
            }
            BOp::GT | BOp::GTE | BOp::LT | BOp::LTE => {
                self.require_num(ta, a);
                self.require_num(tb, b);
                Ok(Some(Bool))
            }
            BOp::PathAppend => {
                // An unknown (`None`) operand type has already produced its own error.
                let ok = |t: &Option<NGLType>| matches!(t, Some(String) | None);
                if !ok(&ta) || !ok(&tb) {
                    self.error_in_line(format!(
                        "Operator </> must be applied to a pair of strings (got {} and {})",
                        type_name(&ta),
                        type_name(&tb)
                    ));
                }
                Ok(Some(String))
            }
            BOp::EQ | BOp::NEQ => {
                let comparable = matches!(
                    (&ta, &tb),
                    (Some(Integer), Some(Integer))
                        | (Some(Double), Some(Double))
                        | (Some(String), Some(String))
                );
                if !comparable {
                    self.error_in_line("Comparison operators (== or !=) must be applied to a pair of strings or numbers");
                }
                Ok(Some(Bool))
            }
        }
    }

    fn check_bool(&mut self, e: &Expression) -> TR<Option<NGLType>> {
        if let Expression::ConstBool(_) = e {
            return Ok(Some(NGLType::Bool));
        }
        let t = self.ngl_type_of(e)?;
        if t.as_ref() != Some(&NGLType::Bool) {
            self.error_in_line(format!(
                "Expected a boolean (True/False) expression, but `{e}` has type {}",
                type_name(&t)
            ));
        }
        Ok(Some(NGLType::Bool))
    }

    fn check_integer(&mut self, e: &Expression) -> TR<Option<NGLType>> {
        if let Expression::ConstInt(_) = e {
            return Ok(Some(NGLType::Integer));
        }
        let t = self.ngl_type_of(e)?;
        if t.as_ref() != Some(&NGLType::Integer) {
            self.error_in_line(format!(
                "Expected an integer expression, but `{e}` has type {}",
                type_name(&t)
            ));
        }
        Ok(Some(NGLType::Integer))
    }

    /// Report an error unless `t` (the already-inferred type of `e`) is numeric or unknown.
    /// Returns the type to carry on with.
    fn require_num(&mut self, t: Option<NGLType>, e: &Expression) -> Option<NGLType> {
        if matches!(t, Some(NGLType::Integer) | Some(NGLType::Double) | None) {
            t
        } else {
            self.error_in_line(format!(
                "Expected a numeric expression, but `{e}` has type {}",
                type_name(&t)
            ));
            Some(NGLType::Double) // a decent guess most of the time
        }
    }

    fn check_num(&mut self, e: &Expression) -> TR<Option<NGLType>> {
        let t = self.ngl_type_of(e)?;
        Ok(self.require_num(t, e))
    }

    /// `x[i]` and `x[a:b]`. Lists can only be indexed with a single element (`x[i]`), while
    /// reads can only be sliced (`x[a:b]`, each bound optional); anything else would fail at
    /// runtime, so it is rejected here.
    fn check_index(&mut self, expr: &Expression, index: &Index) -> TR<Option<NGLType>> {
        match index {
            Index::One(e) => {
                self.check_integer(e)?;
            }
            Index::Two(a, b) => {
                if let Some(a) = a {
                    self.check_integer(a)?;
                }
                if let Some(b) = b {
                    self.check_integer(b)?;
                }
            }
        }
        let (is_read, t) = self.indexable_type(expr)?;
        match (is_read, index) {
            (true, Index::One(_)) => {
                self.error_in_line(
                    "Reads cannot be indexed by a single position, only sliced (e.g., read[5:], read[:50], or read[5:50])",
                );
            }
            (false, Index::Two(..)) => {
                self.error_in_line(
                    "Lists cannot be sliced, only indexed by a single position (e.g., x[0])",
                );
            }
            _ => {}
        }
        Ok(t)
    }

    fn check_indexable(&mut self, e: &Expression) -> TR<Option<NGLType>> {
        Ok(self.indexable_type(e)?.1)
    }

    /// The type of `e` as an indexable value: whether it is a read (as opposed to a list) and the
    /// type of an element (for a read, `Read` itself, as slicing a read returns a read).
    fn indexable_type(&mut self, e: &Expression) -> TR<(bool, Option<NGLType>)> {
        if let Expression::ListExpression(es) = e {
            if es.is_empty() {
                return Ok((false, Some(NGLType::Void)));
            }
            let mut ts = Vec::new();
            for e in es {
                if let Some(t) = self.ngl_type_of(e)? {
                    ts.push(t);
                }
            }
            return match ts.split_first() {
                None => Ok((false, None)),
                Some((t, rest)) => {
                    if !rest.iter().all(|r| r == t) {
                        self.error_in_line("List of mixed type");
                    }
                    Ok((false, Some(t.clone())))
                }
            };
        }
        let t = self.ngl_type_of(e)?;
        match t {
            Some(NGLType::List(btype)) => Ok((false, Some(*btype))),
            Some(NGLType::Read) => Ok((true, Some(NGLType::Read))),
            other => {
                self.error_in_line(format!(
                    "Expected a list, but `{e}` has type {}.",
                    type_name(&other)
                ));
                Ok((false, Some(NGLType::Void)))
            }
        }
    }

    // --- functions & methods -------------------------------------------------

    fn func_info(&mut self, fn_: &FuncName) -> TR<Function> {
        let matched: Vec<Function> = self
            .functions
            .iter()
            .filter(|f| &f.name == fn_)
            .cloned()
            .collect();
        match matched.len() {
            1 => Ok(matched.into_iter().next().unwrap()),
            0 => {
                let names: Vec<&str> = self.functions.iter().map(|f| f.name.0.as_str()).collect();
                let hint = match crate::modules::standard_module_providing(&fn_.0) {
                    Some(m) => format!(
                        "It is provided by the '{m}' module: add `import \"{m}\" version \"{}\"` \
                         after the `ngless` line.",
                        crate::modules::CURRENT_MODULE_VERSION
                    ),
                    None if fn_.0 == "motus" => "It is provided by the motus module, which must \
                        be downloaded and then imported with `local import \"motus\"`."
                        .to_string(),
                    None => crate::suggestion::suggestion_message(&fn_.0, &names),
                };
                let msg = format!("Unknown function '{}'. {hint}", fn_.0);
                self.error_in_line(msg.trim_end().to_string());
                Err(self.cannot_continue())
            }
            _ => {
                self.error_in_line(format!("Too many matches for function '{}'", fn_.0));
                Err(self.cannot_continue())
            }
        }
    }

    fn find_method_info(&mut self, m: &MethodName, self_e: &Expression) -> TR<MethodInfo> {
        let by_name: Vec<MethodInfo> = self
            .methods
            .iter()
            .filter(|mi| &mi.name == m)
            .cloned()
            .collect();
        match by_name.len() {
            1 => Ok(by_name.into_iter().next().unwrap()),
            0 => {
                let names: Vec<&str> = self.methods.iter().map(|mi| mi.name.0.as_str()).collect();
                self.error_in_line(format!(
                    "Cannot find method `{}`. {}",
                    m.0,
                    crate::suggestion::suggestion_message(&m.0, &names)
                ));
                Err(self.cannot_continue())
            }
            _ => match self.ngl_type_of(self_e)? {
                None => {
                    self.error_in_line(format!(
                        "Cannot disambiguate method `{}` as it is called on an expression of unknown type (`{self_e}`).",
                        m.0
                    ));
                    Err(self.cannot_continue())
                }
                Some(self_type) => {
                    let by_type: Vec<MethodInfo> = by_name
                        .into_iter()
                        .filter(|mi| mi.self_type == self_type)
                        .collect();
                    if by_type.len() == 1 {
                        Ok(by_type.into_iter().next().unwrap())
                    } else {
                        self.error_in_line(format!(
                            "Cannot disambiguate method `{}` as it was called on an unsupported type",
                            m.0
                        ));
                        Err(self.cannot_continue())
                    }
                }
            },
        }
    }

    fn check_func_unnamed(&mut self, f: &FuncName, arg: &Expression) -> TR<Option<NGLType>> {
        let targ = self.ngl_type_of(arg)?;
        let fi = self.func_info(f)?;
        match &fi.arg_type {
            Some(etype) => match targ {
                Some(NGLType::List(t)) if fi.allows_auto_comprehension => {
                    self.check_func_type(f, etype, &t);
                    Ok(Some(NGLType::List(Box::new(fi.ret_type.clone()))))
                }
                Some(t) => {
                    self.check_func_type(f, etype, &t);
                    Ok(Some(fi.ret_type.clone()))
                }
                None => {
                    self.error_in_line(format!(
                        "While checking types for function {}.\n\tCould not infer the type of the argument `{arg}`.",
                        f.0
                    ));
                    Err(self.cannot_continue())
                }
            },
            None => Ok(None),
        }
    }

    fn check_func_type(&mut self, f: &FuncName, etype: &NGLType, actual: &NGLType) {
        use NGLType::*;
        match (etype, actual) {
            (Any, Void) => self.error_in_line(format!(
                "Function '{}' can take any type, but the input is of illegal type Void.",
                f.0
            )),
            (Any, _) => {}
            (String, SequenceSet) => {}
            (Union(ts), t) => {
                if !ts.iter().any(|et| trivial_convertable(et, t)) {
                    self.error_in_line(format!(
                        "Function '{}' takes {etype}, but the input has type {t}.",
                        f.0
                    ));
                }
            }
            (t, t2) => {
                if !trivial_convertable(t2, t) {
                    self.error_in_line(format!(
                        "Bad type in function call (function '{}' expects {t} got {t2}).",
                        f.0
                    ));
                }
            }
        }
    }

    fn check_func_kwargs(&mut self, f: &FuncName, args: &[(Variable, Expression)]) -> TR<()> {
        let fi = self.func_info(f)?;
        let ferr = format!("function '{}'", f.0);
        for a in args {
            self.check_one_arg(&ferr, &fi.kwargs, a)?;
        }
        Ok(())
    }

    fn check_one_arg(
        &mut self,
        ferr: &str,
        arginfo: &[crate::modules::ArgInformation],
        (Variable(v), e): &(Variable, Expression),
    ) -> TR<()> {
        let e_type = self.ngl_type_of(e)?;
        let ainfo = arginfo.iter().find(|ai| &ai.name == v);
        match (ainfo, e_type) {
            (None, _) => {
                let names: Vec<&str> = arginfo.iter().map(|ai| ai.name.as_str()).collect();
                let mut msg = format!(
                    "Bad argument '{v}' for {ferr}.\n{}\nThis function takes the following arguments:\n",
                    crate::suggestion::suggestion_message(v, &names)
                );
                for ai in arginfo {
                    msg.push('\t');
                    msg.push_str(&ai.name);
                    msg.push('\n');
                }
                self.error_in_line(msg);
            }
            (_, None) => {}
            (Some(ai), Some(t2)) => {
                if !trivial_convertable(&t2, &ai.atype) {
                    self.error_in_line(format!(
                        "Bad argument type in {ferr}, argument '{v}' (expected {} got {t2}).",
                        ai.atype
                    ));
                }
            }
        }
        Ok(())
    }

    fn require_type(&mut self, def_t: NGLType, e: &Expression) -> TR<NGLType> {
        match self.ngl_type_of(e)? {
            None => {
                self.error_in_line(format!("Could not infer the type of `{e}`"));
                Ok(def_t)
            }
            Some(t) => Ok(t),
        }
    }

    fn check_method_call(
        &mut self,
        m: &MethodName,
        self_e: &Expression,
        arg: Option<&Expression>,
        args: &[(Variable, Expression)],
    ) -> TR<Option<NGLType>> {
        let minfo = self.find_method_info(m, self_e)?;
        let req_self = minfo.self_type.clone();
        let req_arg = minfo.arg_type.clone();
        let stype = self.require_type(req_self.clone(), self_e)?;
        if stype != req_self {
            self.error_in_line(format!(
                "Wrong type for method {}. This method is defined for type {req_self}, but `{self_e}` has type {stype}.",
                m.0
            ));
        }
        let actual_type = match arg {
            Some(a) => self.ngl_type_of(a)?,
            None => None,
        };
        match (actual_type, req_arg) {
            (None, _) => {}
            (Some(_), None) => self.error_in_line(format!(
                "Method {} does not take any unnamed argument (saw `{}`)",
                m.0,
                arg.map(|a| a.to_string()).unwrap_or_default()
            )),
            (Some(t), Some(t2)) => {
                if t != t2 {
                    self.error_in_line(format!("Method {} expects type {t2} got {t}", m.0));
                }
            }
        }
        let ferr = format!("method '{}'", m.0);
        for a in args {
            self.check_one_arg(&ferr, &minfo.kwargs, a)?;
        }
        for ai in minfo.kwargs.iter().filter(|ai| ai.required) {
            let n = args.iter().filter(|(Variable(v), _)| v == &ai.name).count();
            if n == 0 {
                self.error_in_line(format!(
                    "Required argument {} is missing in method call {}.",
                    ai.name, m.0
                ));
            }
        }
        Ok(Some(minfo.return_type))
    }

    // --- annotate Lookups ----------------------------------------------------

    fn add_types(&self, exprs: &[(usize, Expression)]) -> NgResult<Vec<(usize, Expression)>> {
        exprs
            .iter()
            .map(|(lno, e)| Ok((*lno, self.add_types_expr(e)?)))
            .collect()
    }

    fn add_types_expr(&self, e: &Expression) -> NgResult<Expression> {
        use Expression::*;
        Ok(match e {
            Lookup(None, v @ Variable(n)) => {
                let t = self.tmap.get(n).cloned().or_else(|| {
                    self.constants
                        .iter()
                        .find(|(c, _)| c == n)
                        .map(|(_, t)| t.clone())
                });
                match t {
                    Some(t) => Lookup(Some(t), v.clone()),
                    None => {
                        return Err(NgError::script(format!(
                            "Could not assign type to variable '{n}'."
                        )))
                    }
                }
            }
            Lookup(Some(_), _) => e.clone(),
            ListExpression(es) => ListExpression(self.add_types_vec(es)?),
            UnaryOp(op, a) => UnaryOp(*op, Box::new(self.add_types_expr(a)?)),
            BinaryOp(op, a, b) => BinaryOp(
                *op,
                Box::new(self.add_types_expr(a)?),
                Box::new(self.add_types_expr(b)?),
            ),
            Condition(c, t, f) => Condition(
                Box::new(self.add_types_expr(c)?),
                Box::new(self.add_types_expr(t)?),
                Box::new(self.add_types_expr(f)?),
            ),
            IndexExpression(a, ix) => {
                IndexExpression(Box::new(self.add_types_expr(a)?), self.add_types_index(ix)?)
            }
            Assignment(v, a) => Assignment(v.clone(), Box::new(self.add_types_expr(a)?)),
            FunctionCall(fname, a, args, block) => {
                let a = Box::new(self.add_types_expr(a)?);
                let args = self.add_types_args(args)?;
                let block = match block {
                    Some(b) => Some(Block {
                        variable: b.variable.clone(),
                        body: Box::new(self.add_types_expr(&b.body)?),
                    }),
                    None => None,
                };
                FunctionCall(fname.clone(), a, args, block)
            }
            MethodCall(mname, self_e, arg, args) => {
                let self_e = Box::new(self.add_types_expr(self_e)?);
                let arg = match arg {
                    Some(a) => Some(Box::new(self.add_types_expr(a)?)),
                    None => None,
                };
                let args = self.add_types_args(args)?;
                MethodCall(mname.clone(), self_e, arg, args)
            }
            Sequence(es) => Sequence(self.add_types_vec(es)?),
            other => other.clone(),
        })
    }

    fn add_types_vec(&self, es: &[Expression]) -> NgResult<Vec<Expression>> {
        es.iter().map(|e| self.add_types_expr(e)).collect()
    }

    fn add_types_args(
        &self,
        args: &[(Variable, Expression)],
    ) -> NgResult<Vec<(Variable, Expression)>> {
        args.iter()
            .map(|(v, e)| Ok((v.clone(), self.add_types_expr(e)?)))
            .collect()
    }

    fn add_types_index(&self, ix: &Index) -> NgResult<Index> {
        Ok(match ix {
            Index::One(e) => Index::One(Box::new(self.add_types_expr(e)?)),
            Index::Two(a, b) => Index::Two(
                match a {
                    Some(a) => Some(Box::new(self.add_types_expr(a)?)),
                    None => None,
                },
                match b {
                    Some(b) => Some(Box::new(self.add_types_expr(b)?)),
                    None => None,
                },
            ),
        })
    }
}

/// Names of the builtin constants (kept in sync with `type_of_constant`). Used as extra candidates
/// when suggesting a fix for an undefined variable.
const BUILTIN_CONSTANTS: &[&str] = &["STDIN", "STDOUT", "ARGV"];

fn type_of_constant(v: &str) -> Option<NGLType> {
    match v {
        "STDIN" | "STDOUT" => Some(NGLType::String),
        // `ARGV` is the builtin.argv module constant: a list of the command-line arguments.
        "ARGV" => Some(NGLType::List(Box::new(NGLType::String))),
        _ => None,
    }
}

/// The result type of an arithmetic operator applied to operands of the given types: `Integer`
/// if both are integers, `Double` if both are numeric and at least one is a double, and unknown
/// (`None`) if either operand's type is unknown or non-numeric.
fn num_pair_result(ta: Option<NGLType>, tb: Option<NGLType>) -> Option<NGLType> {
    use NGLType::{Double, Integer};
    match (ta, tb) {
        (Some(Integer), Some(Integer)) => Some(Integer),
        (Some(Integer) | Some(Double), Some(Integer) | Some(Double)) => Some(Double),
        _ => None,
    }
}

/// A type for an error message (`unknown` when it could not be inferred).
fn type_name(t: &Option<NGLType>) -> std::string::String {
    match t {
        Some(t) => t.to_string(),
        None => "unknown".into(),
    }
}

fn trivial_convertable(a: &NGLType, b: &NGLType) -> bool {
    matches!((a, b), (NGLType::SequenceSet, NGLType::String)) || a == b
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parse_ngless;

    fn is_ok_text(text: &str) {
        let script = parse_ngless("test", true, text).expect("parse failed");
        if let Err(e) = checktypes(&script, &[], &[]) {
            panic!("Type error on good code: {e} for script:\n{text}");
        }
    }

    fn is_error_text(text: &str) {
        let script = parse_ngless("test", true, text).expect("parse failed");
        assert!(
            checktypes(&script, &[], &[]).is_err(),
            "expected type error for script:\n{text}"
        );
    }

    fn error_text(text: &str) -> String {
        let script = parse_ngless("test", true, text).expect("parse failed");
        checktypes(&script, &[], &[]).unwrap_err().message
    }

    #[test]
    fn independent_errors_are_all_reported() {
        let e = error_text(
            "ngless \"1.6\"\ninput = fastqq(\"x.fq\")\ninput = preprocess(input) using |r|:\n    \
             r = substrim(r, min_quality=25)\nwrite(inptu, ofile=\"o.fq\")\n",
        );
        assert!(e.contains("(line 2): Unknown function 'fastqq'"), "{e}");
        // Line 3 uses the variable whose definition failed: it is not reported again.
        assert!(!e.contains("(line 3)"), "{e}");
        assert!(
            e.contains("(line 5): Could not find variable `inptu`"),
            "{e}"
        );
    }

    #[test]
    fn no_cascading_error_after_a_bad_right_hand_side() {
        let e = error_text("ngless \"1.6\"\nx = \"a\" + 3\n");
        assert_eq!(e.lines().count(), 1, "{e}");
        assert!(e.contains("`\"a\" + 3` adds a value of type String to one of type Integer"));
        assert!(e.contains(".to_string()"), "{e}");
    }

    #[test]
    fn missing_import_is_suggested() {
        let e = error_text("ngless \"1.6\"\nx = lock1([\"a\"])\n");
        assert!(e.contains("import \"parallel\" version \"1.6\""), "{e}");
    }

    fn func_call(name: &str, arg: Expression, args: Vec<(Variable, Expression)>) -> Script {
        Script {
            header: None,
            body: vec![(
                0,
                Expression::FunctionCall(FuncName(name.into()), Box::new(arg), args, None),
            )],
        }
    }

    #[test]
    fn arithmetic_types() {
        is_ok_text("ngless '1.6'\nx = 5 - 3\n__assert(x == 2)\n");
        is_ok_text("ngless '1.6'\nx = 5 - 2.5\n__assert(x == 2.5)\n");
        is_ok_text("ngless '1.6'\nx = 1.0 + 2.0\n__assert(x == 3.0)\n");
        is_ok_text("ngless '1.6'\nx = 1.5 * 2\n__assert(x == 3.0)\n");
        is_error_text("ngless '1.6'\nx = 'a' - 'b'\n");
        is_error_text("ngless '1.6'\nx = 'a' - 1\n");
    }

    /// Mixing integers and doubles yields a double, whichever side the double is on.
    #[test]
    fn numeric_pair_result_type() {
        use NGLType::{Double, Integer};
        assert_eq!(num_pair_result(Some(Integer), Some(Integer)), Some(Integer));
        assert_eq!(num_pair_result(Some(Integer), Some(Double)), Some(Double));
        assert_eq!(num_pair_result(Some(Double), Some(Integer)), Some(Double));
        assert_eq!(num_pair_result(Some(Double), Some(Double)), Some(Double));
        assert_eq!(num_pair_result(None, Some(Integer)), None);
        assert_eq!(num_pair_result(Some(NGLType::String), Some(Integer)), None);
    }

    /// `check_bop` used to infer an operand's type once per candidate type, and each inference
    /// walks the whole operand, so a chain of `+` cost 2^n: a 24-term string concatenation took
    /// half a second and a 200-term one never finished. Building an output path out of several
    /// pieces is ordinary NGLess, so this guards the linear behaviour.
    ///
    /// Run on a worker thread so a regression fails the test in bounded time instead of hanging.
    #[test]
    fn deep_operator_chain_type_checks_in_linear_time() {
        let chain = vec!["\"s\""; 40].join(" + ");
        let text = format!("ngless '1.6'\nx = {chain}\n__assert(x == \"s\")\n");
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let script = parse_ngless("test", true, &text).expect("parse failed");
            let _ = tx.send(checktypes(&script, &[], &[]).is_ok());
        });
        match rx.recv_timeout(std::time::Duration::from_secs(10)) {
            Ok(true) => {}
            Ok(false) => panic!("a 40-term `+` chain should type-check"),
            Err(_) => panic!(
                "type-checking a 40-term `+` chain did not finish in 10s: \
                 `check_bop` is inferring operand types more than once again"
            ),
        }
    }

    #[test]
    fn bad_type_fastq() {
        assert!(checktypes(
            &func_call("fastq", Expression::ConstInt(3), vec![]),
            &[],
            &[]
        )
        .is_err());
    }

    #[test]
    fn good_type_fastq() {
        assert!(checktypes(
            &func_call("fastq", Expression::ConstStr("fastq.fq".into()), vec![]),
            &[],
            &[]
        )
        .is_ok());
    }

    #[test]
    fn invalid_func_fastq_bad_kwarg() {
        let s = func_call(
            "fastq",
            Expression::ConstStr("fastq.fq".into()),
            vec![(Variable("fname".into()), Expression::ConstInt(10))],
        );
        assert!(checktypes(&s, &[], &[]).is_err());
    }

    #[test]
    fn type_complete() {
        is_ok_text(
            "ngless '0.0'\nreads = fastq('input1.fq')\nreads = unique(reads,max_copies=2)\npreprocess(reads) using |read|:\n    read = read[5:]\n    read = substrim(read, min_quality=24)\n    if len(read) < 30:\n        discard\n",
        );
    }

    #[test]
    fn indent_empty_line() {
        is_ok_text(
            "ngless '0.0'\nreads = fastq('input1.fq')\npreprocess(reads) using |read|:\n    read = read[5:]\n    \n    if len(read) < 24:\n        discard\n",
        );
    }

    #[test]
    fn valid_unique_mc() {
        is_ok_text("ngless '0.0'\nx = fastq('fq')\nunique(x, max_copies=10)\n");
    }

    #[test]
    fn invalid_unique_mc() {
        is_error_text("ngless '0.0'\nx = fastq('fq')\nunique(x, max_copies='test')\n");
    }

    #[test]
    fn valid_substrim_mq() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\npreprocess(x) using |read|:\n    read = read[5:]\n    read = substrim(read, min_quality=2)\n",
        );
    }

    #[test]
    fn invalid_substrim_mq() {
        is_error_text(
            "ngless '0.0'\nx = fastq('fq')\npreprocess(x) using |read|:\n    read = read[5:]\n    read = substrim(read, min_quality='2')\n",
        );
    }

    #[test]
    fn invalid_map_ref() {
        is_error_text("ngless '0.0'\nx = fastq('fq')\nmap(x, reference=10)\n");
    }

    #[test]
    fn valid_map_ref() {
        is_ok_text("ngless '0.0'\nx = fastq('fq')\nmap(x, reference='xpto')\n");
    }

    #[test]
    fn valid_count_gff() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, gff_file='xpto')",
        );
    }

    #[test]
    fn invalid_count_gff() {
        is_error_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, gff_file={xpto})",
        );
    }

    #[test]
    fn valid_count_mode() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, mode={union})",
        );
    }

    #[test]
    fn invalid_count_mode() {
        is_error_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, mode='union')",
        );
    }

    #[test]
    fn valid_count_features() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, features=['gene'])",
        );
    }

    #[test]
    fn invalid_count_features() {
        is_error_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\ncount(y, features={gene})",
        );
    }

    #[test]
    fn valid_count_min() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\nz = count(y, features=['gene'], min=10)",
        );
    }

    #[test]
    fn valid_write_format() {
        is_ok_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\nz = count(y, features=['gene'])\nwrite(z, format={tsv})",
        );
    }

    #[test]
    fn invalid_write_format() {
        is_error_text(
            "ngless '0.0'\nx = fastq('fq')\ny = map(x, reference='xpto')\nz = count(y, features=[{gene}])\nwrite(count(z), format='tsv')",
        );
    }

    #[test]
    fn path_append_requires_strings() {
        is_ok_text("ngless '0.0'\nx = 'a' </> 'b'\n");
        is_error_text("ngless '0.0'\nx = 1 </> 2\n");
        is_error_text("ngless '0.0'\nx = 'a' </> 2\n");
        is_error_text("ngless '0.0'\nx = 'a' </> True\n");
    }

    #[test]
    fn index_forms() {
        is_ok_text("ngless '0.0'\nx = [1, 2, 3]\ny = x[0]\n");
        is_error_text("ngless '0.0'\nx = [1, 2, 3]\ny = x[0:2]\n");
        is_error_text("ngless '0.0'\nx = [1, 2, 3][:]\n");
        let pre = |body: &str| {
            format!(
                "ngless '0.0'\ninput = fastq('fq')\npreprocess(input) using |read|:\n    {body}\n"
            )
        };
        for ok in [
            "read = read[:]",
            "read = read[5:]",
            "read = read[:5]",
            "read = read[2:5]",
        ] {
            is_ok_text(&pre(ok));
        }
        is_error_text(&pre("read = read[5]"));
    }

    fn type_warnings(text: &str) -> Vec<(usize, String)> {
        let script = parse_ngless("test", true, text).expect("parse failed");
        match checktypes_with_warnings(&script, &[], &[]) {
            Ok((_, ws)) => ws,
            Err(e) => panic!("Type error on good code: {e} for script:\n{text}"),
        }
    }

    #[test]
    fn possibly_unassigned_variable_warns() {
        let ws = type_warnings("ngless '0.0'\nif False:\n    x = 1\nprintln(x)\nprintln(x)\n");
        assert_eq!(ws.len(), 1, "got: {ws:?}");
        assert_eq!(ws[0].0, 4);
        assert!(ws[0].1.contains("`x` may be used before it is assigned"));
        // Only assigned in the `else` branch.
        let ws =
            type_warnings("ngless '0.0'\nif False:\n    y = 1\nelse:\n    x = 1\nprintln(x)\n");
        assert_eq!(ws.len(), 1, "got: {ws:?}");
        // Assigned before the `if`, or in both branches (including nested ones): no warning.
        for text in [
            "ngless '0.0'\nx = 0\nif False:\n    x = 1\nprintln(x)\n",
            "ngless '0.0'\nif False:\n    x = 1\nelse:\n    x = 2\nprintln(x)\n",
            "ngless '0.0'\nif False:\n    x = 1\nelse:\n    if True:\n        x = 2\n    else:\n        x = 3\nprintln(x)\n",
            "ngless '0.0'\nif False:\n    x = 1\n    println(x)\n",
        ] {
            assert!(type_warnings(text).is_empty(), "unexpected warning for:\n{text}");
        }
    }

    #[test]
    fn mixed_addition() {
        is_error_text("ngless '0.0'\nnglessIsNotJS = 1 + '2'\n");
    }

    /// Type-check `text` and return the error message (panicking if it type-checks cleanly).
    fn type_error_message(text: &str) -> String {
        let script = parse_ngless("test", true, text).expect("parse failed");
        match checktypes(&script, &[], &[]) {
            Ok(_) => panic!("expected a type error for script:\n{text}"),
            Err(e) => e.to_string(),
        }
    }

    #[test]
    fn unknown_function_suggests_closest() {
        let msg = type_error_message("ngless '0.0'\nx = fastq('fq')\nprepricess(x)\n");
        assert!(
            msg.contains("Did you mean 'preprocess' (closest match)?"),
            "got: {msg}"
        );
    }

    #[test]
    fn unknown_variable_suggests_closest() {
        let msg = type_error_message("ngless '0.0'\ninput = fastq('fq')\nunique(inputt)\n");
        assert!(
            msg.contains("Could not find variable `inputt`. Did you mean 'input' (closest match)?"),
            "got: {msg}"
        );
    }

    #[test]
    fn unknown_variable_no_false_suggestion() {
        // `zzz` is not close to any defined name, so no "Did you mean" is appended.
        let msg = type_error_message("ngless '0.0'\ninput = fastq('fq')\nunique(zzz)\n");
        assert!(msg.contains("Could not find variable `zzz`."), "got: {msg}");
        assert!(!msg.contains("Did you mean"), "got: {msg}");
    }

    #[test]
    fn bad_argument_suggests_closest() {
        let msg =
            type_error_message("ngless '0.0'\nx = fastq('fq')\nmap(x, referense='sacCer3')\n");
        assert!(
            msg.contains("Did you mean 'reference' (closest match)?"),
            "got: {msg}"
        );
    }
}
