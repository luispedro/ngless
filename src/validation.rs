//! Validation passes, mirroring `NGLess/Validation.hs` and `NGLess/ValidationIO.hs`.
//!
//! Each pass walks the script and accumulates error messages. [`validate`] runs the pure passes
//! and fails if any fired; [`validate_io`] runs the checks that touch the filesystem (input
//! files readable, output directories present, references resolvable).

use crate::ast::*;
use crate::errors::{NgError, NgResult};
use crate::modules::{
    builtin_methods, ArgCheck, ArgInformation, Function, FunctionCheck, MethodInfo,
};

/// Run all pure validation passes. `funcs` are the functions available (from the imported
/// modules); `constants` are module constant names. Methods always come from the builtin set
/// (as in the Haskell `findMethod`). Returns `Ok(())` if the script is valid.
pub fn validate(funcs: &[Function], constants: &[String], script: &Script) -> NgResult<()> {
    let methods = builtin_methods();
    let mut errs: Vec<String> = Vec::new();
    errs.extend(validate_variables(constants, script));
    errs.extend(validate_function_req_args(funcs, script));
    errs.extend(validate_symbol_in_args(funcs, &methods, script));
    errs.extend(validate_stdin_used_once(script));
    errs.extend(validate_map_ref(script));
    errs.extend(validate_no_constant_assignments(constants, script));
    errs.extend(validate_pure_functions(funcs, script));
    warn_write_ofile(script);
    errs.extend(validate_block_assignments(script));
    errs.extend(validate_statements(script));
    // Samtools-module check: only active when the module's functions are in scope.
    if funcs.iter().any(|f| f.name.0 == "samtools_sort") {
        errs.extend(validate_select_unique_not_sorted(script));
    }
    if errs.is_empty() {
        Ok(())
    } else {
        Err(NgError::script(errs.join("\n")))
    }
}

/// Run the IO-dependent validation pass (mirrors `validateIO` in `ValidationIO.hs`): an eager,
/// up-front search for problems that would otherwise only surface once interpretation reaches the
/// offending call. It checks that constant input files exist and are readable, that constant output
/// directories exist and are writable (warning on overwrite), that `map(..., reference=...)` names a
/// known reference, and runs the `count()` feature check. Collected errors are joined and returned
/// as a single script error (matching Main.hs joining with blank lines); the `count` check throws
/// directly, as in Haskell.
///
/// `funcs` is the full function table (to look up the `FileReadable`/`FileWritable` argument tags);
/// `search_path` is used to expand `<...>`-placeholder input paths exactly as interpretation will.
pub fn validate_io(
    funcs: &[Function],
    search_path: &[String],
    script: &Script,
    module_reference_names: &[String],
) -> NgResult<()> {
    let mut errs: Vec<String> = Vec::new();
    validate_read_inputs(funcs, search_path, script, &mut errs);
    validate_ofile(funcs, script, &mut errs);
    check_references_exist(script, module_reference_names, &mut errs);
    // `validateCount` throws directly rather than accumulating (it calls `executeCountCheck`), so it
    // runs last and propagates, mirroring the Haskell ordering.
    validate_count(script)?;
    if errs.is_empty() {
        Ok(())
    } else {
        Err(NgError::script(errs.join("\n\n")))
    }
}

/// `validateReadInputs`: for every call argument tagged `FileReadable` whose value is a constant
/// string (a literal or a variable that traces to a unique constant assignment), check that the file
/// exists and is readable, expanding `<...>` placeholders through the search path first.
fn validate_read_inputs(
    funcs: &[Function],
    search_path: &[String],
    script: &Script,
    errs: &mut Vec<String>,
) {
    for (lno, e) in &script.body {
        let mut local: Vec<String> = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(f, arg, args, _) = x {
                if let Some(finfo) = find_function(funcs, f) {
                    let mut check =
                        |fname: &str| check_file_readable_io(fname, search_path, &mut local);
                    if finfo.arg_checks.contains(&ArgCheck::FileReadable) {
                        validate_str_val(arg, script, &mut check);
                    }
                    for ainfo in &finfo.kwargs {
                        if ainfo.checks.contains(&ArgCheck::FileReadable) {
                            if let Some(v) = lookup_arg(args, &ainfo.name) {
                                validate_str_val(v, script, &mut check);
                            }
                        }
                    }
                }
            }
        });
        errs.extend(add_lno(*lno, local));
    }
}

/// `checkFileReadable'`: expand the path through the search path, then report a problem with the
/// first existing candidate (or that no candidate could be found at all).
fn check_file_readable_io(fname: &str, search_path: &[String], local: &mut Vec<String>) {
    let candidates = crate::interpret::expand_path_candidates(fname, search_path);
    match candidates.iter().find(|p| std::path::Path::new(p).exists()) {
        Some(p) => {
            if let Some(err) = crate::suggestion::check_file_readable(p) {
                local.push(err);
            }
        }
        None => local.push(format!("Could not find necessary input file {fname}")),
    }
}

/// `validateOFile`: for every call argument tagged `FileWritable` whose value is a constant string,
/// check that the output directory exists and is writable, and warn when an existing file would be
/// overwritten. Paths that are only partly constant are handled by [`check_ofile_dir_io`].
fn validate_ofile(funcs: &[Function], script: &Script, errs: &mut Vec<String>) {
    // A script typically writes several files to the same output directory; report each directory
    // once rather than once per `write()`.
    let mut seen_dirs: Vec<String> = Vec::new();
    for (lno, e) in &script.body {
        let mut local: Vec<String> = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(f, arg, args, _) = x {
                if let Some(finfo) = find_function(funcs, f) {
                    if finfo.arg_checks.contains(&ArgCheck::FileWritable) {
                        check_ofile_expr(arg, script, &mut local, &mut seen_dirs);
                    }
                    for ainfo in &finfo.kwargs {
                        if ainfo.checks.contains(&ArgCheck::FileWritable) {
                            if let Some(v) = lookup_arg(args, &ainfo.name) {
                                check_ofile_expr(v, script, &mut local, &mut seen_dirs);
                            }
                        }
                    }
                }
            }
        });
        errs.extend(add_lno(*lno, local));
    }
}

/// Check one output-path expression: fully constant paths are checked in full, otherwise the
/// constant leading directory (if any) is checked.
fn check_ofile_expr(
    e: &Expression,
    script: &Script,
    local: &mut Vec<String>,
    seen_dirs: &mut Vec<String>,
) {
    match const_str_val(e, script) {
        Some(ofile) => check_ofile_io(&ofile, local),
        None => check_ofile_dir_io(e, script, local, seen_dirs),
    }
}

/// `checkOFileV`: collect any directory problem, and warn (not error) if the file already exists.
fn check_ofile_io(ofile: &str, local: &mut Vec<String>) {
    if let Some(err) = crate::interpret::check_ofile(ofile) {
        local.push(err);
    }
    if std::path::Path::new(ofile).exists() {
        // Mirrors `outputListLno' WarningOutput`, which carries no explicit line number here.
        crate::output::warn(
            0,
            &format!("Writing to file '{ofile}' will overwrite existing file."),
        );
    }
}

/// A path such as `OUTPUT_DIRECTORY </> sample.name() + '.sam'` is not known until the script runs,
/// but its leading directory *is* known statically. Check that directory up front so a missing
/// output directory aborts before any work is done, rather than after mapping/assembly when the
/// `write()` is finally reached.
///
/// Paths that are *fully* statically known are left alone: for those,
/// [`crate::transform::add_file_checks`] floats a `__check_ofile` up to the point where the path
/// becomes known, which reports the complete file name (see `tests/error-ofile-complex`).
fn check_ofile_dir_io(
    e: &Expression,
    script: &Script,
    local: &mut Vec<String>,
    seen_dirs: &mut Vec<String>,
) {
    let Some(dir) = const_dir_prefix(e, script) else {
        return;
    };
    if seen_dirs.contains(&dir) {
        return;
    }
    seen_dirs.push(dir.clone());
    if let Some(err) = crate::interpret::check_odir(&dir) {
        local.push(err);
    }
}

/// The directory part of the constant leading text of `e`, if that pins down a directory (i.e. the
/// constant prefix contains a `/`). Returns `None` when nothing can be said statically, or when the
/// whole path is static (handled elsewhere, see [`check_ofile_dir_io`]).
fn const_dir_prefix(e: &Expression, script: &Script) -> Option<String> {
    let (prefix, complete) = const_str_prefix(e, script);
    if complete {
        return None;
    }
    let (dir, _) = prefix.rsplit_once('/')?;
    // An empty directory means the path is rooted at `/`, which always exists.
    if dir.is_empty() {
        None
    } else {
        Some(dir.to_string())
    }
}

/// The constant leading text of a string-valued expression, plus whether the *whole* expression was
/// constant. Concatenation (`+`) and path append (`</>`) are followed as long as the left operand is
/// fully known; the first non-constant operand ends the prefix.
///
/// Note that `a </> b` evaluates to just `b` when `b` is absolute, so a non-constant right operand
/// only yields a prefix under the (overwhelmingly common) assumption that it is a relative path.
fn const_str_prefix(e: &Expression, script: &Script) -> (String, bool) {
    match e {
        Expression::ConstStr(s) => (s.clone(), true),
        Expression::Lookup(_, var) => match try_const_string(var, script) {
            Some(s) => (s, true),
            None => (String::new(), false),
        },
        Expression::BinaryOp(op @ (BOp::Add | BOp::PathAppend), a, b) => {
            let (pa, complete_a) = const_str_prefix(a, script);
            if !complete_a {
                return (pa, false);
            }
            let (pb, complete_b) = const_str_prefix(b, script);
            match op {
                BOp::Add => (format!("{pa}{pb}"), complete_b),
                // `</>`: with a known right operand the join is exact; otherwise all that is known
                // is that the result continues below `pa`.
                _ if complete_b => (crate::values::path_append(&pa, &pb), true),
                _ if pa.is_empty() => (String::new(), false),
                _ if pa.ends_with('/') => (pa, false),
                _ => (format!("{pa}/"), false),
            }
        }
        _ => (String::new(), false),
    }
}

/// `checkReferencesExist`: a `map(..., reference=...)` whose constant value is neither a builtin
/// reference name/alias nor an existing file on disk is an error (with a "did you mean" suggestion).
fn check_references_exist(
    script: &Script,
    module_reference_names: &[String],
    errs: &mut Vec<String>,
) {
    // Module-contributed reference names precede the builtin names, mirroring the `allnames`
    // ordering in `checkReferencesExist` (`(ename <$> refs) ++ builtin ...`).
    let mut allnames: Vec<String> = module_reference_names.to_vec();
    allnames.extend(crate::reference::builtin_reference_names());
    for (lno, e) in &script.body {
        let mut local: Vec<String> = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(FuncName(name), _, args, _) = x {
                if name == "map" {
                    if let Some(v) = lookup_arg(args, "reference") {
                        validate_str_val(v, script, &mut |r| {
                            if !allnames.iter().any(|n| n == r) {
                                let exists = std::path::Path::new(r).is_file();
                                let mut msg = format!(
                                    "Could not find reference {r} (it is neither built in nor in any of the loaded modules).\n"
                                );
                                if exists {
                                    msg.push_str(&format!(
                                        "\n\tDid you mean to use the argument `fafile` to specify the FASTA file `{r}`?\n\tmap() uses the argument `reference` for builtin references and `fafile` for a FASTA file path."
                                    ));
                                }
                                msg.push_str(&crate::suggestion::suggestion_message(r, &allnames));
                                msg.push_str("\n\tValid options are:");
                                for v in &allnames {
                                    msg.push_str(&format!("\n\t\t - {v}"));
                                }
                                local.push(msg);
                            }
                        });
                    }
                }
            }
        });
        errs.extend(add_lno(*lno, local));
    }
}

/// `validateCount` (mirrors `ValidationIO.hs`): run `executeCountCheck` on `count()` calls whose
/// keyword arguments are all statically known. The only check performed is that, in functional-map
/// mode, every requested feature is a column of the map file. Errors propagate directly.
fn validate_count(script: &Script) -> NgResult<()> {
    for (lno, e) in &script.body {
        let mut calls: Vec<Vec<(Variable, Expression)>> = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(FuncName(name), _, kwargs, None) = x {
                if name == "count" {
                    calls.push(kwargs.clone());
                }
            }
        });
        for kwargs in &calls {
            // Reject argument combinations where an annotation source would be silently
            // ignored. This is presence-based (not value-based), so it fires regardless of
            // whether the argument values are static.
            check_count_annotation_sources(kwargs, *lno)?;
            // Only run when every keyword argument is statically known (`constantKWArgs`).
            if !kwargs.iter().all(|(_, v)| is_static(v)) {
                continue;
            }
            let fmap = kwargs
                .iter()
                .find(|(k, _)| k.0 == "functional_map")
                .and_then(|(_, v)| static_string(v));
            let Some(fmap) = fmap else { continue };
            let features = kwargs
                .iter()
                .find(|(k, _)| k.0 == "features")
                .and_then(|(_, v)| static_string_list(v))
                .unwrap_or_default();
            crate::count::check_functional_features(&fmap, &features, *lno)?;
        }
    }
    Ok(())
}

/// Reject `count()` calls that specify more than one annotation source.
///
/// The annotation to use is chosen by a fixed precedence in `parse_count_opts`
/// (seqname > functional_map > gff_file > reference), so passing several sources at once silently
/// discards all but the winner. Haskell only errored on the `gff_file` + `functional_map` pair
/// (`parseAnnotationMode`); this check is stricter — it fails early on *any* ambiguous combination
/// so no argument is quietly ignored. `features=["seqname"]` counts as a source, since in that mode
/// `gff_file`/`functional_map`/`reference` are all discarded.
fn check_count_annotation_sources(kwargs: &[(Variable, Expression)], lno: usize) -> NgResult<()> {
    let mut sources: Vec<&str> = Vec::new();
    // `features=["seqname"]` selects seqname mode; only then does it act as an annotation source.
    if let Some((_, v)) = kwargs.iter().find(|(k, _)| k.0 == "features") {
        if static_string_list(v).as_deref() == Some(&["seqname".to_string()][..]) {
            sources.push("features=[\"seqname\"]");
        }
    }
    for name in ["functional_map", "gff_file", "reference"] {
        if kwargs.iter().any(|(k, _)| k.0 == name) {
            sources.push(name);
        }
    }
    if sources.len() > 1 {
        return Err(NgError::script(format!(
            "In call to count() [line {lno}]: ambiguous annotation source. Only one of \
             features=[\"seqname\"], functional_map, gff_file, or reference may be given, but got: \
             {}. Remove the extra argument(s) so that none is silently ignored.",
            sources.join(", ")
        )));
    }
    Ok(())
}

/// `validateStrVal`: apply `f` to the string value of `e` when it is a constant — either a literal
/// `ConstStr` or a `Lookup` of a variable that traces to a unique constant string assignment.
fn validate_str_val(e: &Expression, script: &Script, f: &mut dyn FnMut(&str)) {
    if let Some(v) = const_str_val(e, script) {
        f(&v);
    }
}

/// The constant string value of `e`, if it is a literal or a variable that traces to a unique
/// constant assignment (the two cases `validateStrVal` handles).
fn const_str_val(e: &Expression, script: &Script) -> Option<String> {
    match e {
        Expression::ConstStr(v) => Some(v.clone()),
        Expression::Lookup(_, var) => try_const_string(var, script),
        _ => None,
    }
}

/// `tryConstValue` (for strings): if the script has exactly one top-level assignment to `var` and
/// its right-hand side is a constant string, return that string.
fn try_const_string(var: &Variable, script: &Script) -> Option<String> {
    let assigned: Vec<&Expression> = script
        .body
        .iter()
        .filter_map(|(_, e)| match e {
            Expression::Assignment(v, rhs) if v == var => Some(rhs.as_ref()),
            _ => None,
        })
        .collect();
    match assigned.as_slice() {
        [rhs] => static_string(rhs),
        _ => None,
    }
}

/// Whether `e` is a fully static expression (mirrors `staticValue` returning `Just`).
fn is_static(e: &Expression) -> bool {
    match e {
        Expression::ConstStr(_)
        | Expression::ConstInt(_)
        | Expression::ConstBool(_)
        | Expression::ConstSymbol(_) => true,
        Expression::BinaryOp(_, a, b) => is_static(a) && is_static(b),
        Expression::ListExpression(es) => es.iter().all(is_static),
        _ => false,
    }
}

/// Extract a list of constant strings from a `features=` argument (a single string or a list).
fn static_string_list(e: &Expression) -> Option<Vec<String>> {
    match e {
        Expression::ConstStr(s) => Some(vec![s.clone()]),
        Expression::ListExpression(es) => es.iter().map(static_string).collect(),
        _ => None,
    }
}

// --- generic traversal ----------------------------------------------------

/// Call `f` on `e` and every sub-expression (mirrors `recursiveAnalyse`).
fn recursive_analyse(e: &Expression, f: &mut dyn FnMut(&Expression)) {
    f(e);
    match e {
        Expression::ListExpression(es) | Expression::Sequence(es) => {
            for c in es {
                recursive_analyse(c, f);
            }
        }
        Expression::UnaryOp(_, a) => recursive_analyse(a, f),
        Expression::BinaryOp(_, a, b) => {
            recursive_analyse(a, f);
            recursive_analyse(b, f);
        }
        Expression::Condition(c, t, fe) => {
            recursive_analyse(c, f);
            recursive_analyse(t, f);
            recursive_analyse(fe, f);
        }
        Expression::IndexExpression(a, ix) => {
            recursive_analyse(a, f);
            match ix {
                Index::One(i) => recursive_analyse(i, f),
                Index::Two(a, b) => {
                    if let Some(a) = a {
                        recursive_analyse(a, f);
                    }
                    if let Some(b) = b {
                        recursive_analyse(b, f);
                    }
                }
            }
        }
        Expression::Assignment(_, a) => recursive_analyse(a, f),
        Expression::FunctionCall(_, arg, args, block) => {
            recursive_analyse(arg, f);
            for (_, v) in args {
                recursive_analyse(v, f);
            }
            if let Some(b) = block {
                recursive_analyse(&b.body, f);
            }
        }
        Expression::MethodCall(_, self_e, arg, args) => {
            recursive_analyse(self_e, f);
            if let Some(a) = arg {
                recursive_analyse(a, f);
            }
            for (_, v) in args {
                recursive_analyse(v, f);
            }
        }
        _ => {}
    }
}

fn find_function<'a>(funcs: &'a [Function], f: &FuncName) -> Option<&'a Function> {
    funcs.iter().find(|fi| &fi.name == f)
}

fn find_method<'a>(methods: &'a [MethodInfo], m: &MethodName) -> Option<&'a MethodInfo> {
    methods.iter().find(|mi| &mi.name == m)
}

fn lookup_arg<'a>(args: &'a [(Variable, Expression)], name: &str) -> Option<&'a Expression> {
    args.iter()
        .find(|(Variable(v), _)| v == name)
        .map(|(_, e)| e)
}

/// Prefix each message with `Error on line {lno}: ` (mirrors `addLno`).
fn add_lno(lno: usize, errs: Vec<String>) -> Vec<String> {
    errs.into_iter()
        .map(|e| format!("Error on line {lno}: {e}"))
        .collect()
}

/// `Line {lno}: ` prefix (mirrors `tell1lno`).
fn line_msg(lno: usize, msg: String) -> String {
    format!("Line {lno}: {msg}")
}

// --- individual checks ----------------------------------------------------

/// Check that every variable is assigned before it is used. A block variable (`r` in
/// `preprocess(...) using |r|:`) is only defined inside its block.
fn validate_variables(constants: &[String], script: &Script) -> Vec<String> {
    struct Scope<'a> {
        defined: Vec<String>,
        /// Block variables seen so far: (variable, function, line).
        block_vars: Vec<(&'a str, &'a str, usize)>,
        errs: Vec<String>,
        lno: usize,
    }
    fn walk<'a>(e: &'a Expression, sc: &mut Scope<'a>) {
        match e {
            Expression::Lookup(_, Variable(v)) => {
                if !sc.defined.contains(v) {
                    let msg = match sc.block_vars.iter().find(|(bv, _, _)| bv == v) {
                        Some((_, f, l)) => format!(
                            "Variable `{v}` is only defined inside the `using |{v}|:` block of \
                             `{f}` (line {l}), and cannot be used outside it. To use the result \
                             of `{f}`, use the variable it is assigned to."
                        ),
                        None => format!(
                            "Could not find variable `{v}`. {}",
                            crate::suggestion::suggestion_message(v, &sc.defined)
                        ),
                    };
                    sc.errs
                        .push(format!("Error on line {}: {}", sc.lno, msg.trim_end()));
                }
            }
            Expression::Assignment(Variable(v), rhs) => {
                walk(rhs, sc);
                sc.defined.push(v.clone());
            }
            Expression::FunctionCall(FuncName(f), arg, args, block) => {
                walk(arg, sc);
                for (_, a) in args {
                    walk(a, sc);
                }
                if let Some(b) = block {
                    // Only the block variable can be assigned inside a block (see
                    // `validate_block_assignments`), so nothing defined inside outlives it.
                    let n = sc.defined.len();
                    sc.defined.push(b.variable.0.clone());
                    walk(&b.body, sc);
                    sc.defined.truncate(n);
                    sc.block_vars.push((&b.variable.0, f, sc.lno));
                }
            }
            Expression::ListExpression(es) | Expression::Sequence(es) => {
                for c in es {
                    walk(c, sc);
                }
            }
            Expression::UnaryOp(_, a) => walk(a, sc),
            Expression::BinaryOp(_, a, b) => {
                walk(a, sc);
                walk(b, sc);
            }
            Expression::Condition(c, t, f) => {
                walk(c, sc);
                walk(t, sc);
                walk(f, sc);
            }
            Expression::IndexExpression(a, ix) => {
                walk(a, sc);
                match ix {
                    Index::One(i) => walk(i, sc),
                    Index::Two(a, b) => {
                        for x in [a, b].into_iter().flatten() {
                            walk(x, sc);
                        }
                    }
                }
            }
            Expression::MethodCall(_, self_e, arg, args) => {
                walk(self_e, sc);
                if let Some(a) = arg {
                    walk(a, sc);
                }
                for (_, a) in args {
                    walk(a, sc);
                }
            }
            Expression::ConstStr(_)
            | Expression::ConstInt(_)
            | Expression::ConstDouble(_)
            | Expression::ConstBool(_)
            | Expression::ConstSymbol(_)
            | Expression::BuiltinConstant(_)
            | Expression::Continue
            | Expression::Discard
            | Expression::Optimized(_) => {}
        }
    }
    let mut sc = Scope {
        defined: constants.to_vec(),
        block_vars: Vec::new(),
        errs: Vec::new(),
        lno: 0,
    };
    for (lno, e) in &script.body {
        sc.lno = *lno;
        walk(e, &mut sc);
    }
    sc.errs
}

fn validate_function_req_args(funcs: &[Function], script: &Script) -> Vec<String> {
    let mut out = Vec::new();
    for (lno, e) in &script.body {
        let mut local = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(f, _, args, _) = x {
                match find_function(funcs, f) {
                    None => local.push(format!("Function {f} not found.")),
                    Some(finfo) => {
                        let used: Vec<&str> =
                            args.iter().map(|(Variable(k), _)| k.as_str()).collect();
                        for ai in &finfo.kwargs {
                            if ai.required && !used.contains(&ai.name.as_str()) {
                                local.push(format!("Function {f} requires argument {}.", ai.name));
                            }
                        }
                    }
                }
            }
        });
        out.extend(add_lno(*lno, local));
    }
    out
}

fn validate_symbol_in_args(
    funcs: &[Function],
    methods: &[MethodInfo],
    script: &Script,
) -> Vec<String> {
    fn show_a(legal: &[String]) -> String {
        legal
            .iter()
            .map(|s| format!("{{{s}}}"))
            .collect::<Vec<_>>()
            .join(", ")
    }
    fn check_symbol(
        who: &str,
        argname: &str,
        expr: &Expression,
        legal: &[String],
        out: &mut Vec<String>,
    ) {
        match expr {
            Expression::ConstSymbol(s) => {
                if !legal.contains(s) {
                    match crate::suggestion::find_suggestion(s, legal) {
                        Some(sug) => out.push(format!(
                            "Argument `{argname}` (for {who}) got {{{s}}}.\n\tDid you mean {{{}}} ({})\n\nLegal arguments are: [{}]",
                            sug.suggestion,
                            sug.reason,
                            show_a(legal)
                        )),
                        None => out.push(format!(
                            "Argument: `{argname}` (for {who}) expects one of {} but got {{{s}}}",
                            show_a(legal)
                        )),
                    }
                }
            }
            Expression::ListExpression(es) => {
                for e in es {
                    check_symbol(who, argname, e, legal, out);
                }
            }
            _ => {}
        }
    }
    fn symbol_legal(checks: &[ArgCheck]) -> Option<&[String]> {
        checks.iter().find_map(|c| match c {
            ArgCheck::Symbol(ss) => Some(ss.as_slice()),
            _ => None,
        })
    }

    let mut out = Vec::new();
    for (lno, e) in &script.body {
        let mut local = Vec::new();
        recursive_analyse(e, &mut |x| match x {
            Expression::FunctionCall(f, arg0, args, _) => match find_function(funcs, f) {
                None => local.push(format!("Function '{f}' not found")),
                Some(finfo) => {
                    if let Some(legal) = symbol_legal(&finfo.arg_checks) {
                        check_symbol(
                            &format!("function {f}"),
                            "main arg",
                            arg0,
                            legal,
                            &mut local,
                        );
                    }
                    for (Variable(v), e) in args {
                        match finfo.kwargs.iter().find(|ai| &ai.name == v) {
                            None => {
                                local.push(format!("Function '{f}' does not accept argument '{v}'"))
                            }
                            Some(ai) => {
                                if let Some(legal) = symbol_legal(&ai.checks) {
                                    check_symbol(&format!("function {f}"), v, e, legal, &mut local);
                                }
                            }
                        }
                    }
                }
            },
            Expression::MethodCall(m, _, arg0, args) => match find_method(methods, m) {
                None => local.push(format!("Method'{m}' not found")),
                Some(minfo) => {
                    let mut all: Vec<(String, &Expression)> = Vec::new();
                    if let Some(a) = arg0 {
                        all.push(("__0".to_string(), a));
                    }
                    for (Variable(v), e) in args {
                        all.push((v.clone(), e));
                    }
                    for (v, e) in all {
                        let legal = allowed_method(minfo, &v);
                        check_symbol(&format!("method {m}"), &v, e, &legal, &mut local);
                    }
                }
            },
            _ => {}
        });
        out.extend(add_lno(*lno, local));
    }
    out
}

fn allowed_method(minfo: &MethodInfo, v: &str) -> Vec<String> {
    minfo
        .kwargs
        .iter()
        .find(|ai: &&ArgInformation| ai.name == v)
        .and_then(|ai| {
            ai.checks.iter().find_map(|c| match c {
                ArgCheck::Symbol(ss) => Some(ss.clone()),
                _ => None,
            })
        })
        .unwrap_or_default()
}

fn validate_stdin_used_once(script: &Script) -> Vec<String> {
    let mut out = Vec::new();
    let mut prev: Option<usize> = None;
    for (lno, e) in &script.body {
        if constant_used("STDIN", e) {
            if let Some(p) = prev {
                out.push(line_msg(
                    *lno,
                    format!("STDIN can only be used once (previously used on line {p})."),
                ));
            }
            prev = Some(*lno);
        }
    }
    out
}

/// Whether any expression in the script writes to `STDOUT` (mirrors `uses_STDOUT` in
/// `Validation.hs`). When true, NGLess suppresses the run header so it does not corrupt the
/// data stream (mirrors `setQuiet` on `uses_STDOUT`).
pub fn uses_stdout(script: &Script) -> bool {
    script.body.iter().any(|(_, e)| constant_used("STDOUT", e))
}

fn constant_used(k: &str, e: &Expression) -> bool {
    match e {
        Expression::BuiltinConstant(Variable(k2)) => k == k2,
        Expression::ListExpression(es) | Expression::Sequence(es) => {
            es.iter().any(|e| constant_used(k, e))
        }
        Expression::UnaryOp(_, a) | Expression::Assignment(_, a) => constant_used(k, a),
        Expression::BinaryOp(_, a, b) => constant_used(k, a) || constant_used(k, b),
        Expression::Condition(a, b, c) => {
            constant_used(k, a) || constant_used(k, b) || constant_used(k, c)
        }
        Expression::IndexExpression(a, ix) => {
            constant_used(k, a)
                || match ix {
                    Index::One(i) => constant_used(k, i),
                    Index::Two(a, b) => {
                        a.as_ref().is_some_and(|a| constant_used(k, a))
                            || b.as_ref().is_some_and(|b| constant_used(k, b))
                    }
                }
        }
        Expression::FunctionCall(_, e, args, b) => {
            constant_used(k, e)
                || args.iter().any(|(_, e)| constant_used(k, e))
                || b.as_ref().is_some_and(|b| constant_used(k, &b.body))
        }
        _ => false,
    }
}

fn validate_map_ref(script: &Script) -> Vec<String> {
    let mut out = Vec::new();
    for (lno, e) in &script.body {
        let mut local = Vec::new();
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(FuncName(name), _, args, _) = x {
                if name == "map" {
                    let r = lookup_arg(args, "reference");
                    let fa = lookup_arg(args, "fafile");
                    match (r, fa) {
                        (None, None) => local.push(
                            "Either fafile or reference must be specified in argument to map function".to_string(),
                        ),
                        (Some(_), Some(_)) => local.push(
                            "You cannot specify both fafile and reference in arguments to map function".to_string(),
                        ),
                        _ => {}
                    }
                }
            }
        });
        out.extend(add_lno(*lno, local));
    }
    out
}

/// `checkUnique` (samtools module): selecting unique reads from a `samtools_sort`ed read set is an
/// error, since uniqueness is computed per read-name group which sorting destroys. For each
/// `v = select(w, keep_if=[..{unique}..])`, trace `w`'s assignment chain backwards; if any link is
/// a `samtools_sort`, report an error.
fn validate_select_unique_not_sorted(script: &Script) -> Vec<String> {
    let mut out = Vec::new();
    for (i, (lno, e)) in script.body.iter().enumerate() {
        if let Expression::Assignment(_, rhs) = e {
            if let Expression::FunctionCall(FuncName(name), arg, kwargs, None) = rhs.as_ref() {
                if name == "select" && selects_unique(kwargs) {
                    if let Expression::Lookup(_, Variable(v)) = arg.as_ref() {
                        // Preceding statements, most-recent first (mirrors `map snd rest`).
                        let preceding: Vec<&Expression> =
                            script.body[..i].iter().rev().map(|(_, e)| e).collect();
                        if traces_to_sort(v, &preceding) {
                            out.push(line_msg(
                                *lno,
                                format!(
                                    "Cannot select unique reads from a sorted mappedreadset (at line {lno}).\n\tConsider selecting, *then* sorting."
                                ),
                            ));
                        }
                    }
                }
            }
        }
    }
    out
}

/// Whether `kwargs` contains `keep_if=` with a `{unique}` symbol (possibly inside a list).
fn selects_unique(kwargs: &[(Variable, Expression)]) -> bool {
    fn has_unique(e: &Expression) -> bool {
        match e {
            Expression::ConstSymbol(s) => s == "unique",
            Expression::ListExpression(vs) => vs.iter().any(has_unique),
            _ => false,
        }
    }
    kwargs
        .iter()
        .any(|(Variable(k), v)| k == "keep_if" && has_unique(v))
}

/// Trace variable `v` back through `preceding` assignments (most-recent first): a `samtools_sort`
/// link means sorted; a `Lookup` link continues the trace through the new variable.
fn traces_to_sort(v: &str, preceding: &[&Expression]) -> bool {
    let target = v.to_string();
    for (idx, e) in preceding.iter().enumerate() {
        if let Expression::Assignment(Variable(v2), expr) = e {
            if *v2 == target {
                match expr.as_ref() {
                    Expression::FunctionCall(FuncName(n), _, _, _) if n == "samtools_sort" => {
                        return true
                    }
                    Expression::Lookup(_, Variable(v3)) => {
                        return traces_to_sort(v3, &preceding[idx + 1..])
                    }
                    _ => return false,
                }
            }
        }
    }
    false
}

fn validate_no_constant_assignments(constants: &[String], script: &Script) -> Vec<String> {
    let mut active: Vec<String> = vec!["STDIN".into(), "STDOUT".into()];
    active.extend(constants.iter().cloned());
    let mut out = Vec::new();
    for (lno, e) in &script.body {
        if let Expression::Assignment(Variable(v), _) = e {
            if active.contains(v) {
                out.push(line_msg(
                    *lno,
                    format!("assignment to constant `{v}` is illegal."),
                ));
            }
            // `T.all isUpper v`: a name whose every character is an uppercase letter is a
            // constant (digits/underscores make `isUpper` false, so they are not).
            if !v.is_empty() && v.chars().all(char::is_uppercase) {
                active.push(v.clone());
            }
        }
    }
    out
}

fn validate_pure_functions(funcs: &[Function], script: &Script) -> Vec<String> {
    let version00 = matches!(&script.header, Some(h) if h.version == "0.0");
    let is_pure = |f: &FuncName| {
        find_function(funcs, f)
            .map(|fi| fi.checks.contains(&FunctionCheck::ReturnAssigned))
            .unwrap_or(false)
    };
    let mut out = Vec::new();
    for (lno, e) in &script.body {
        if let Expression::FunctionCall(fname, _, _, _) = e {
            if fname.0 == "preprocess" {
                if !version00 {
                    out.push(line_msg(*lno, "Preprocess must be assigned to an output (behaviour changed from version 0.0)".to_string()));
                }
            } else if is_pure(fname) {
                out.push(line_msg(*lno, format!("Result of calling function `{}` should be assigned to a variable (this function has no effect otherwise).", fname.0)));
            }
        }
    }
    out
}

/// `validateWriteOName` in the original looks up an argument named "oname" (write actually
/// uses "ofile"), so it is effectively dormant; ported faithfully.
/// Warn about `write()` calls that are probably mistakes (they still run):
///
/// - reads (a `ReadSet`) written to a file whose name says it holds something else (`.sam`,
///   `.fa`, ...): the file is written in FastQ format whatever its name;
/// - two statements writing to the same (constant) file name, so that the second overwrites the
///   output of the first. Writes in different branches of an `if` are not compared.
///
/// (This replaces `validateWriteOName`, which never fired: it looked for an `oname` argument,
/// but the argument of `write()` is `ofile`.)
fn warn_write_ofile(script: &Script) {
    const COMPRESSION: &[&str] = &[".gz", ".bz2", ".xz", ".zst", ".zstd"];
    const NOT_FASTQ: &[&str] = &["sam", "bam", "fa", "fasta", "fna", "tsv", "csv", "txt"];
    let mut written: std::collections::HashMap<String, usize> = std::collections::HashMap::new();
    for (lno, e) in &script.body {
        if let Expression::Condition(..) = e {
            continue;
        }
        recursive_analyse(e, &mut |x| {
            let Expression::FunctionCall(FuncName(name), arg0, args, _) = x else {
                return;
            };
            if name != "write" {
                return;
            }
            let Some(ofile) = lookup_arg(args, "ofile").and_then(static_string) else {
                return;
            };
            if let Expression::Lookup(Some(NGLType::ReadSet), _) = arg0.as_ref() {
                let base = COMPRESSION
                    .iter()
                    .find_map(|c| ofile.strip_suffix(c))
                    .unwrap_or(&ofile);
                if let Some((_, ext)) = base.rsplit_once('.') {
                    if NOT_FASTQ.contains(&ext.to_ascii_lowercase().as_str()) {
                        crate::output::warn(
                            *lno,
                            &format!(
                                "Reads are written to '{ofile}' in FastQ format, although the \
                                 file name ends in '.{ext}' (use '.fq' or '.fq.gz')."
                            ),
                        );
                    }
                }
            }
            if ofile == "/dev/stdout" {
                return;
            }
            if let Some(prev) = written.insert(ofile.clone(), *lno) {
                crate::output::warn(
                    *lno,
                    &format!(
                        "This line writes to '{ofile}', as line {prev} already does: the output \
                         of line {prev} will be overwritten."
                    ),
                );
            }
        });
    }
}

/// Minimal `staticValue` for string constants (enough for `warn_write_ofile`).
fn static_string(e: &Expression) -> Option<String> {
    match e {
        Expression::ConstStr(s) => Some(s.clone()),
        _ => None,
    }
}

fn validate_block_assignments(script: &Script) -> Vec<String> {
    fn go(lno: usize, e: &Expression, out: &mut Vec<String>) {
        match e {
            Expression::Assignment(_, rhs) => go(lno, rhs, out),
            Expression::FunctionCall(FuncName(fname), _, _, Some(block)) => {
                let var = &block.variable.0;
                recursive_analyse(&block.body, &mut |x| {
                    if let Expression::Assignment(Variable(v2), _) = x {
                        if v2 != var {
                            out.push(line_msg(lno, format!("Inside blocks, only the block variable (in this case `{var}`) can be assigned to (when analysing function `{fname}`).")));
                        }
                    }
                });
            }
            _ => {}
        }
    }
    let mut out = Vec::new();
    for (lno, e) in &script.body {
        go(*lno, e, &mut out);
    }
    out
}

/// Check that every statement position holds something the interpreter can actually execute.
///
/// The parser accepts a bare expression as a statement, but neither `interpret_top` nor
/// `interpret_block_stmt` has a case for one: there is nothing to do with its value. Reaching the
/// interpreter that way produced a `should_not_occur` error, i.e. the "please report this bug"
/// banner, for what is really a mistake in the user's script. Catching it here reports it as an
/// ordinary script error, and makes `ngless -n` useful for this class of typo.
fn validate_statements(script: &Script) -> Vec<String> {
    /// Statements allowed at the top level (mirrors the cases of `interpret_top`).
    fn top(lno: usize, e: &Expression, out: &mut Vec<String>) {
        match e {
            Expression::Assignment(_, _) | Expression::FunctionCall(..) => {}
            Expression::Condition(_, t_branch, f_branch) => {
                top(lno, t_branch, out);
                top(lno, f_branch, out);
            }
            Expression::Sequence(es) => {
                for e in es {
                    top(lno, e, out);
                }
            }
            other => out.push(line_msg(lno, no_effect_msg(other))),
        }
    }

    /// Statements allowed inside a `using |var|:` block (mirrors `interpret_block_stmt`).
    fn in_block(lno: usize, e: &Expression, out: &mut Vec<String>) {
        match e {
            Expression::Assignment(_, _) | Expression::Discard | Expression::Continue => {}
            Expression::Condition(_, t_branch, f_branch) => {
                in_block(lno, t_branch, out);
                in_block(lno, f_branch, out);
            }
            Expression::Sequence(es) => {
                for e in es {
                    in_block(lno, e, out);
                }
            }
            other => out.push(line_msg(lno, no_effect_msg(other))),
        }
    }

    fn no_effect_msg(e: &Expression) -> String {
        if let Expression::Discard | Expression::Continue = e {
            return format!(
                "`{e}` can only be used inside a block (`preprocess(...) using |read|:` or \
                 `select(...) using |mr|:`)."
            );
        }
        let hint = match e {
            // `x = 5 - 3` used to parse as `x = 5` followed by the statement `-3`; `-` is now a
            // binary operator, but a stray operator can still strand an expression like this.
            Expression::UnaryOp(..) | Expression::BinaryOp(..) => " (a stray operator, perhaps?)",
            _ => "",
        };
        format!(
            "This expression is not a statement{hint}: its value is computed and then discarded, \
             which has no effect. Assign it to a variable or remove it: `{e}`"
        )
    }

    let mut out = Vec::new();
    for (lno, e) in &script.body {
        top(*lno, e, &mut out);
        // Block bodies can be nested anywhere inside the statement (`x = preprocess(y) using ...`),
        // so they are collected separately rather than through `top`.
        recursive_analyse(e, &mut |x| {
            if let Expression::FunctionCall(_, _, _, Some(block)) = x {
                in_block(*lno, &block.body, &mut out);
            }
        });
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::modules::builtin_functions;
    use crate::parser::parse_ngless;

    fn funcs() -> Vec<Function> {
        builtin_functions()
    }

    fn is_ok(text: &str) {
        let script = parse_ngless("test", true, text).expect("parse failed");
        if let Err(e) = validate(&funcs(), &[], &script) {
            panic!("Validation should have passed for:\n{text}\ngot: {e}");
        }
    }

    fn is_error(text: &str) {
        let script = parse_ngless("test", true, text).expect("parse failed");
        assert!(
            validate(&funcs(), &[], &script).is_err(),
            "Validation should have errored for:\n{text}"
        );
    }

    #[test]
    fn block_variable_is_not_defined_after_its_block() {
        let script = parse_ngless(
            "test",
            true,
            "ngless \"1.6\"\ninput = fastq(\"a.fq\")\ninput = preprocess(input) using |r|:\n    \
             r = substrim(r, min_quality=25)\nwrite(r, ofile=\"o.fq\")\n",
        )
        .unwrap();
        let e = validate(&funcs(), &[], &script).unwrap_err();
        assert!(
            e.message
                .contains("Error on line 5: Variable `r` is only defined inside"),
            "{e}"
        );
        // Inside the block, it is fine.
        is_ok(
            "ngless \"1.6\"\ninput = fastq(\"a.fq\")\ninput = preprocess(input) using |r|:\n    \
               r = substrim(r, min_quality=25)\nwrite(input, ofile=\"o.fq\")\n",
        );
    }

    /// A bare expression in statement position has no effect; it used to reach the interpreter and
    /// come back as an internal ("please report this bug") error.
    #[test]
    fn bare_top_level_expression() {
        is_error("ngless '1.6'\nx = 5\n-3\n");
        is_error("ngless '1.6'\nx = 5\nx\n");
        is_error("ngless '1.6'\nx = 5\nx + 1\n");
        is_error("ngless '1.6'\ndiscard\n");
        is_error("ngless '1.6'\nif True:\n    1 + 1\n");
    }

    #[test]
    fn statements_are_accepted() {
        is_ok("ngless '1.6'\nx = 5 - 3\nprint(x)\n");
        is_ok("ngless '1.6'\nif True:\n    print(1)\nelse:\n    print(2)\n");
    }

    /// Inside a block, `discard`/`continue` are statements but a bare expression still is not.
    #[test]
    fn bare_expression_inside_block() {
        is_ok("ngless '1.6'\ninput = fastq('input.fq')\ninput = preprocess(input) using |read|:\n    if len(read) < 20:\n        discard\n");
        is_error("ngless '1.6'\ninput = fastq('input.fq')\ninput = preprocess(input) using |read|:\n    len(read)\n");
    }

    #[test]
    fn bad_function_attr_count() {
        is_error("ngless '1.5'\ncount(annotated, features='gene')");
    }

    #[test]
    fn bad_symbol_arg() {
        is_error("ngless '1.4'\ninput = fastq('input.fq.gz')\nwrite(\n    map(input, reference='sacCer3'),\n            ofile='result.sam',\n            format={yolo})\n");
    }

    #[test]
    fn bad_symbol_arg_suggests_closest() {
        // `{sma}` is a near-miss for the legal `{sam}` write format.
        let script = parse_ngless(
            "test",
            true,
            "ngless '1.4'\ninput = fastq('input.fq.gz')\nwrite(\n    map(input, reference='sacCer3'),\n            ofile='result.sam',\n            format={sma})\n",
        )
        .expect("parse failed");
        let msg = validate(&funcs(), &[], &script)
            .expect_err("expected validation error")
            .to_string();
        assert!(
            msg.contains("Did you mean {sam} (closest match)"),
            "got: {msg}"
        );
    }

    #[test]
    fn map_not_assigned() {
        is_error("ngless '1.5'\ninput = fasq('input.fq.gz')\nmap(input,reference='sacCer3')\n");
    }

    #[test]
    fn good_function_attr_map() {
        is_ok("ngless '1.5'\ninput = fastq('input.fq.gz')\nwrite(\n    map(input, reference='sacCer3'),\n            ofile='result.sam',\n            format={sam})\n");
    }

    #[test]
    fn validate_internal_call_empty_mods() {
        // mods = [] => no functions known; every call is "not found".
        let script = parse_ngless(
            "test",
            true,
            "ngless '1.5'\nwrite(select(samfile('f.sam'), keep_if=[{matched}]), ofile=STDOUT)\n",
        )
        .unwrap();
        assert!(validate(&[], &[], &script).is_err());
    }

    #[test]
    fn no_assign_constant() {
        is_error("ngless '1.5'\nCONST = 1\nCONST = 2\n");
    }

    #[test]
    fn assign_variable_ok() {
        is_ok("ngless '1.5'\nnotConst = 1\nnotConst = 2\n");
    }

    // --- count() annotation-source conflicts ------------------------------

    fn count_sources_result(kwargs: &[(&str, Expression)]) -> NgResult<()> {
        let kwargs: Vec<(Variable, Expression)> = kwargs
            .iter()
            .map(|(k, v)| (Variable(k.to_string()), v.clone()))
            .collect();
        check_count_annotation_sources(&kwargs, 3)
    }

    #[test]
    fn count_single_source_ok() {
        assert!(
            count_sources_result(&[("gff_file", Expression::ConstStr("a.gff".into()))]).is_ok()
        );
        assert!(count_sources_result(&[(
            "features",
            Expression::ListExpression(vec![Expression::ConstStr("seqname".into())])
        )])
        .is_ok());
        // `features` for a gff/functional_map run is not an annotation source on its own.
        assert!(count_sources_result(&[
            (
                "features",
                Expression::ListExpression(vec![Expression::ConstStr("gene".into())])
            ),
            ("gff_file", Expression::ConstStr("a.gff".into())),
        ])
        .is_ok());
    }

    #[test]
    fn count_gff_and_functional_map_conflict() {
        assert!(count_sources_result(&[
            ("gff_file", Expression::ConstStr("a.gff".into())),
            ("functional_map", Expression::ConstStr("b.map".into())),
        ])
        .is_err());
    }

    #[test]
    fn count_seqname_with_gff_conflict() {
        assert!(count_sources_result(&[
            (
                "features",
                Expression::ListExpression(vec![Expression::ConstStr("seqname".into())])
            ),
            ("gff_file", Expression::ConstStr("a.gff".into())),
        ])
        .is_err());
    }

    #[test]
    fn count_reference_with_gff_conflict() {
        assert!(count_sources_result(&[
            ("gff_file", Expression::ConstStr("a.gff".into())),
            ("reference", Expression::ConstStr("sacCer3".into())),
        ])
        .is_err());
    }

    // --- IO validation (`validate_io`) ------------------------------------

    /// Create a unique temp FASTQ file and return its path; the caller is responsible for removal.
    fn temp_fastq(tag: &str) -> std::path::PathBuf {
        let p = std::env::temp_dir().join(format!("ngless_io_{tag}_{}.fq", std::process::id()));
        std::fs::write(&p, b"@r\nACGT\n+\nIIII\n").unwrap();
        p
    }

    #[test]
    fn io_missing_input_file_errors() {
        let script = parse_ngless(
            "test",
            true,
            "ngless '1.5'\ninput = fastq('/no/such/path/xyz.fq')\n",
        )
        .unwrap();
        let e = validate_io(&funcs(), &[], &script, &[])
            .expect_err("missing input should error")
            .to_string();
        assert!(e.contains("xyz.fq"), "got: {e}");
    }

    #[test]
    fn io_existing_input_file_ok() {
        let p = temp_fastq("ok");
        let txt = format!("ngless '1.5'\ninput = fastq('{}')\n", p.display());
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        assert!(r.is_ok(), "got: {:?}", r.err());
    }

    #[test]
    fn io_input_file_via_constant_variable_errors() {
        // A variable that traces to a unique constant string is checked too (`tryConstValue`).
        let script = parse_ngless(
            "test",
            true,
            "ngless '1.5'\nfname = '/no/such/path/traced.fq'\ninput = fastq(fname)\n",
        )
        .unwrap();
        let e = validate_io(&funcs(), &[], &script, &[])
            .expect_err("missing input should error")
            .to_string();
        assert!(e.contains("traced.fq"), "got: {e}");
    }

    #[test]
    fn io_unknown_reference_errors() {
        let p = temp_fastq("ref");
        let ofile = std::env::temp_dir().join("ngless_io_out.sam");
        let txt = format!(
            "ngless '1.5'\ninput = fastq('{}')\nmapped = map(input, reference='no_such_ref')\nwrite(mapped, ofile='{}')\n",
            p.display(),
            ofile.display(),
        );
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        let e = r.expect_err("unknown reference should error").to_string();
        assert!(
            e.contains("Could not find reference no_such_ref"),
            "got: {e}"
        );
    }

    #[test]
    fn io_builtin_reference_ok() {
        let p = temp_fastq("builtinref");
        let ofile = std::env::temp_dir().join("ngless_io_out2.sam");
        let txt = format!(
            "ngless '1.5'\ninput = fastq('{}')\nmapped = map(input, reference='sacCer3')\nwrite(mapped, ofile='{}')\n",
            p.display(),
            ofile.display(),
        );
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        assert!(r.is_ok(), "got: {:?}", r.err());
    }

    #[test]
    fn io_missing_output_dir_of_computed_path_errors() {
        // The file name is only known at run time, but its directory is statically known: the
        // check must still fire (and only once, even though two files are written there).
        let p = temp_fastq("missingodir");
        let txt = format!(
            "ngless '1.6'\nOUT = '/no/such/dir'\ninput = fastq('{}')\nwrite(input, ofile=OUT </> input.name() + '.fq.gz')\nwrite(input, ofile=OUT </> input.name() + '.2.fq.gz')\n",
            p.display(),
        );
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        let e = r.expect_err("missing output dir should error").to_string();
        assert!(
            e.contains("Output directory /no/such/dir does not exist"),
            "got: {e}"
        );
        assert_eq!(e.matches("Output directory").count(), 1, "got: {e}");
    }

    #[test]
    fn io_existing_output_dir_of_computed_path_ok() {
        let p = temp_fastq("odir");
        let dir = std::env::temp_dir();
        let txt = format!(
            "ngless '1.6'\nOUT = '{}'\ninput = fastq('{}')\nwrite(input, ofile=OUT </> input.name() + '.fq.gz')\n",
            dir.display(),
            p.display(),
        );
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        assert!(r.is_ok(), "got: {:?}", r.err());
    }

    #[test]
    fn io_computed_path_without_constant_directory_ok() {
        // Nothing is statically known about the directory here, so no check can be made.
        let p = temp_fastq("nodir");
        let txt = format!(
            "ngless '1.6'\ninput = fastq('{}')\nwrite(input, ofile=input.name() + '.fq.gz')\n",
            p.display(),
        );
        let script = parse_ngless("test", true, &txt).unwrap();
        let r = validate_io(&funcs(), &[], &script, &[]);
        std::fs::remove_file(&p).ok();
        assert!(r.is_ok(), "got: {:?}", r.err());
    }

    #[test]
    fn const_dir_prefix_cases() {
        let prefix = |txt: &str| {
            let script = parse_ngless(
                "test",
                true,
                &format!("ngless '1.6'\nOUT = 'outputs'\nprint({txt})\n"),
            )
            .unwrap();
            let e = match &script.body[1].1 {
                Expression::FunctionCall(_, arg, _, _) => (**arg).clone(),
                other => panic!("unexpected: {other:?}"),
            };
            const_dir_prefix(&e, &script)
        };
        // `ARGV[1]` stands in for any value that is only known at run time.
        assert_eq!(prefix("OUT </> ARGV[1]"), Some("outputs".to_string()));
        assert_eq!(
            prefix("OUT + '/sub/' + ARGV[1]"),
            Some("outputs/sub".to_string())
        );
        assert_eq!(prefix("'no_slash' + ARGV[1]"), None);
        assert_eq!(prefix("'/' + ARGV[1]"), None);
        assert_eq!(prefix("ARGV[1] + '/out.txt'"), None);
        // A fully static path is left to the `__check_ofile` transform.
        assert_eq!(prefix("OUT </> 'f.txt'"), None);
    }

    #[test]
    fn io_missing_output_dir_errors() {
        let txt =
            "ngless '1.5'\ninput = fastq('whatever')\nwrite(input, ofile='/no/such/dir/out.fq')\n";
        let script = parse_ngless("test", true, txt).unwrap();
        let e = validate_io(&funcs(), &[], &script, &[])
            .expect_err("missing output dir should error")
            .to_string();
        assert!(
            e.contains("directory /no/such/dir does not exist"),
            "got: {e}"
        );
    }
}
