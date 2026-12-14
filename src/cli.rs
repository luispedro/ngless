//! Command-line script-execution flow, mirroring the `DefaultMode` path of `Execs/Main.hs`:
//! load → parse → version gate → type check → validate → interpret.
//!
//! Argument parsing is hand-rolled for the subset of flags currently used (notably by
//! `run-tests.sh`): `-n/--validate-only`, `-t/--temporary-directory`,
//! `--keep-temporary-files`, `-q/--quiet`, `-v/--verbosity`, `--trace`, `--debug`,
//! `--no-header`, and a single positional script path.

use crate::ast::NGLType;
use crate::errors::{NgError, NgResult};
use crate::modules::{builtin_functions, NGLVersion};
use crate::output::{self, ColorSetting, Verbosity};

/// The single language version this build implements. NGLess is now Rust-only and supports
/// exactly one language version; there is no longer a range of accepted versions or a separate
/// "effective" version. A script must declare exactly this version; anything else is a hard error.
const LANGUAGE_VERSION: NGLVersion = NGLVersion { major: 1, minor: 7 };

#[derive(Default)]
struct RunOpts {
    script: Option<String>,
    validate_only: bool,
    quiet: bool,
    /// `-v/--verbosity quiet|normal|full` (mirrors `parseVerbosity`). Defaults to `Normal`.
    verbosity: Verbosity,
    /// `--trace`: highest verbosity mode — print all levels, including `Trace` (mirrors
    /// `trace_flag`/`nConfTrace`).
    trace: bool,
    no_header: bool,
    debug: String,
    temp_dir: Option<String>,
    /// `--keep-temporary-files`/`--no-keep-temporary-files`: whether to delete temporary files at
    /// the end of the run (mirrors the `keep_temporary_files` triSwitch → `nConfKeepTemporaryFiles`).
    /// `None` falls through to the config value.
    keep_temporary_files: Option<bool>,
    search_path: Vec<String>,
    /// `--subsample`: keep only a deterministic 1/10 of the reads on FASTQ load (mirrors
    /// `nConfSubsample`); also appends `.subsampled` to write outputs.
    subsample: bool,
    /// `-j/--jobs`/`--threads`: number of threads for NGLess's own parallel work and for the
    /// thread count handed to external tools. `0` means "unset" and resolves to 1 (the Haskell
    /// default, `NThreads 1`); `auto` resolves to the detected CPU count at parse time.
    n_threads: usize,
    /// `--strict-threads`/`--no-strict-threads`: strictly respect `--jobs` by reserving one core
    /// for NGLess/system work when invoking external mappers (mirrors the `strict-threads`
    /// triSwitch → `nConfStrictThreads`). `None` falls through to the config value.
    strict_threads: Option<bool>,
    /// `-c/--config-file`: extra configuration files to read (required to exist), applied after the
    /// default locations so they take precedence (mirrors `config_files`).
    config_files: Vec<String>,
    /// `--index-path`: where to store mapper indices (mirrors `nConfIndexStorePath`); when set, it
    /// overrides the config-file `index-path`.
    index_path: Option<String>,
    /// `-e/--script`: inline script source (mirrors `InlineScript`). When set there is no version
    /// requirement and the script name is `"inline"` (and is not prepended to `ARGV`).
    inline_script: Option<String>,
    /// `-p/--print-last`: wrap the last statement in `write(<expr>, ofile=STDOUT)` (mirrors
    /// `wrapPrint`/`print_last`).
    print_last: bool,
    /// `--color auto|no|yes|force`: colour override (mirrors `parseColor`). `None` falls through to
    /// the config value; otherwise it overrides the config-file `color` key.
    color: Option<ColorSetting>,
    /// `--experimental-features`: gate for the export modes (mirrors `experimentalFeatures`; its
    /// *only* effect in Haskell). Parsed here; consumed by Phase 3.
    experimental_features: bool,
    /// `--export-json FILE`: serialise the original and transformed script (mirrors `exportJSON`).
    export_json: Option<String>,
    /// `--create-report`/`--no-create-report`: whether to write the HTML report directory (mirrors
    /// the `createReportDirectory` triSwitch). `None` falls through to the config value.
    create_report: Option<bool>,
    /// `-o/--html-report-directory DIR`: HTML report output directory (mirrors
    /// `html_report_directory`). Parsed here; consumed once the HTML report lands.
    html_report_directory: Option<String>,
    /// Positional arguments after the script path, exposed (with the script path) as `ARGV`.
    extra_args: Vec<String>,
}

/// Top-level execution mode, mirroring `CmdArgs.NGLessMode`. `lib::run` peels off the
/// informational `infoOption`s (`--version*`/`--date-short`/`--help`) first; everything else is
/// dispatched here. All modes — [`Mode::Default`], [`Mode::PrintPath`], [`Mode::CheckInstall`], the
/// download sub-modes, and [`Mode::CreateReferencePack`] — are implemented.
enum Mode {
    /// `DefaultMode`: load → parse → type check → validate → interpret a script.
    Default(Box<RunOpts>),
    /// `--print-path EXEC` (`PrintPathMode`).
    PrintPath(String),
    /// `--check-install [--verbose]` (`CheckInstallMode`).
    CheckInstall { verbose: bool },
    /// `--install-reference-data REF` (`InstallReferenceMode`).
    InstallReferenceData(String),
    /// `--download-file --download-url URL --local-file PATH` (`DownloadFileMode`).
    DownloadFile { url: String, local: String },
    /// `--download-demo NAME` (`DownloadDemoMode`).
    DownloadDemo(String),
    /// `--create-reference-pack --output-name NAME --genome-url URL [--gtf-url URL]
    /// [--functional-map-url URL]` (`CreateReferencePackMode`).
    CreateReferencePack {
        output_name: String,
        genome_url: String,
        gtf_url: Option<String>,
        functional_map_url: Option<String>,
    },
}

/// Entry point for the non-informational command line (everything except the `infoOption`s
/// `--version*`/`--date-short`/`-h/--help`, which short-circuit in `lib::run`). Dispatches on the
/// execution mode (`CmdArgs.NGLessMode`) and returns the process exit code.
pub fn run_cli(args: &[String]) -> i32 {
    let mode = match parse_mode(args) {
        Ok(m) => m,
        Err(e) => {
            eprintln!("{e}");
            return 1;
        }
    };
    match mode {
        Mode::Default(opts) => exec_default(&opts),
        Mode::PrintPath(exec) => crate::print_path(&exec),
        Mode::CheckInstall { verbose } => crate::check_install(verbose),
        Mode::InstallReferenceData(refname) => exec_install_reference(&refname),
        Mode::DownloadFile { url, local } => exec_download_file(&url, &local),
        Mode::DownloadDemo(name) => exec_download_demo(&name),
        Mode::CreateReferencePack {
            output_name,
            genome_url,
            gtf_url,
            functional_map_url,
        } => exec_create_reference_pack(
            &output_name,
            &genome_url,
            gtf_url.as_deref(),
            functional_map_url.as_deref(),
        ),
    }
}

/// The long options, for suggesting a correction to a misspelled one.
const LONG_OPTIONS: &[&str] = &[
    "--validate-only",
    "--quiet",
    "--trace",
    "--no-trace",
    "--subsample",
    "--strict-threads",
    "--no-strict-threads",
    "--keep-temporary-files",
    "--no-keep-temporary-files",
    "--create-report",
    "--no-create-report",
    "--print-last",
    "--experimental-features",
    "--script",
    "--color",
    "--export-json",
    "--html-report-directory",
    "--jobs",
    "--threads",
    "--temporary-directory",
    "--verbosity",
    "--debug",
    "--search-path",
    "--config-file",
    "--index-path",
    "--no-header",
    "--version",
    "--help",
    "--check-install",
    "--print-path",
    "--install-reference-data",
    "--download-file",
    "--download-demo",
    "--create-reference-pack",
];

/// Options whose value is the next argument (`--option VALUE`), in every mode. Short options are
/// listed after [`expand_short_options`] has split them off (`-eTEXT` is `-e`, `TEXT`).
const VALUE_OPTIONS: &[&str] = &[
    "-e",
    "--script",
    "--color",
    "--export-json",
    "-o",
    "--html-report-directory",
    "-j",
    "--jobs",
    "--threads",
    "-t",
    "--temporary-directory",
    "-v",
    "--verbosity",
    "--debug",
    "--search-path",
    "-c",
    "--config-file",
    "--index-path",
    "--print-path",
    "--install-reference-data",
    "--download-demo",
    "--download-url",
    "--local-file",
    "--output-name",
    "--genome-url",
    "--gtf-url",
    "--functional-map-url",
];

/// Does `arg` (one raw argument) take the next argument as its value? True for a value option, and
/// for a cluster of short options ending in one with no attached value (`-ne`, but not `-eTEXT`).
fn takes_value(arg: &str) -> bool {
    if VALUE_OPTIONS.contains(&arg) {
        return true;
    }
    if arg.len() < 2 || !arg.starts_with('-') || arg.starts_with("--") {
        return false;
    }
    let expanded = expand_short_options(&[arg.to_string()]);
    let n = expanded.len();
    // The cluster ends in a value option, unless that "option" is itself the attached value of the
    // one before it (as in `-e-e`, the inline script `-e`).
    VALUE_OPTIONS.contains(&expanded[n - 1].as_str())
        && (n == 1 || !VALUE_OPTIONS.contains(&expanded[n - 2].as_str()))
}

/// Which arguments are in option position: all of them except the values of options that take one
/// (see [`takes_value`]). The informational flags (`--version`, `--help`, ...) and the sub-mode
/// flags (`--check-install`, `--download-demo`, ...) are recognised anywhere on the command line,
/// but only in option position: a value, such as the inline script in `ngless -e --version`,
/// is never taken for a flag.
pub(crate) fn option_mask(args: &[String]) -> Vec<bool> {
    let mut mask = vec![true; args.len()];
    let mut i = 0;
    while i < args.len() {
        if takes_value(&args[i]) && i + 1 < args.len() {
            mask[i + 1] = false;
            i += 1;
        }
        i += 1;
    }
    mask
}

/// The position of the first argument equal to `flag` that is in option position.
fn find_flag(args: &[String], mask: &[bool], flag: &str) -> Option<usize> {
    (0..args.len()).find(|&i| mask[i] && args[i] == flag)
}

/// Read a required named option (`--name VALUE` or `--name=VALUE`) from the raw argument list. Used
/// by the download sub-modes, whose options are plain `strOption`s (no `=`-vs-space distinction in
/// optparse).
fn named_option(args: &[String], name: &str) -> NgResult<String> {
    let prefix = format!("{name}=");
    let mask = option_mask(args);
    for (i, a) in args.iter().enumerate() {
        if !mask[i] {
            continue;
        }
        if a == name {
            return args
                .get(i + 1)
                .cloned()
                .ok_or_else(|| NgError::script(format!("Option {name} requires a value")));
        }
        if let Some(v) = a.strip_prefix(&prefix) {
            return Ok(v.to_string());
        }
    }
    Err(NgError::script(format!("Missing required option {name}")))
}

/// Read an optional named option (`--name VALUE` or `--name=VALUE`); returns `None` when absent
/// (mirrors `optional (strOption ...)`).
fn named_option_opt(args: &[String], name: &str) -> Option<String> {
    named_option(args, name).ok()
}

/// Initialise the process-global configuration for the non-`Default` sub-modes, mirroring
/// `initConfiguration` in `main'` (which runs before every `modeExec`). The download sub-modes need
/// the resolved `download-url`/data-directory configuration; they take no `-c/--config-file`, so
/// only the default config-file locations are read.
fn init_submode_config() -> NgResult<()> {
    let config = crate::configuration::read_config_files(&[])?;
    crate::configuration::init_global(config);
    Ok(())
}

/// `--install-reference-data REF` (`InstallReferenceMode`): download and install a builtin
/// reference. Mirrors `modeExec (InstallReferenceMode ref)`: a non-builtin reference is rejected,
/// otherwise the data is installed at the version-`Nothing` default version (1.5).
fn exec_install_reference(refname: &str) -> i32 {
    if let Err(e) = init_submode_config() {
        report_fatal_error(&e);
        return 1;
    }
    if !crate::reference::is_builtin_reference(refname) {
        // Mirrors the Haskell `error (concat ["Reference ", ref, " is not a known reference."])`.
        eprintln!("Reference {refname} is not a known reference.");
        return 1;
    }
    // The `--install-reference-data` mode only handles builtin references (checked above), so no
    // module references are in scope here.
    match crate::reference::install_data(refname, &[]) {
        Ok(_) => 0,
        Err(e) => {
            report_fatal_error(&e);
            1
        }
    }
}

/// `--download-file --download-url URL --local-file PATH` (`DownloadFileMode`): download a single
/// file to a local path. Mirrors `modeExec (DownloadFileMode url local)`.
fn exec_download_file(url: &str, local: &str) -> i32 {
    if let Err(e) = init_submode_config() {
        report_fatal_error(&e);
        return 1;
    }
    match crate::reference::download_file(url, std::path::Path::new(local)) {
        Ok(()) => 0,
        Err(e) => {
            report_fatal_error(&e);
            1
        }
    }
}

/// `--download-demo NAME` (`DownloadDemoMode`): download and unpack a demo dataset into the current
/// directory. Mirrors `modeExec (DownloadDemoMode demo)`, including the known-demo list and the
/// "Unknown demo" suggestion message.
fn exec_download_demo(name: &str) -> i32 {
    const KNOWN: [&str; 2] = ["gut-short", "ocean-short"];
    if !KNOWN.contains(&name) {
        // Reproduce the Haskell stderr block verbatim: red "Unknown demo", the suggestion message,
        // an "Available demos are:" header, the tab-bulleted list, then a colour reset.
        const RED: &str = "\u{1b}[31m";
        const RESET: &str = "\u{1b}[0m";
        let suggestion = crate::suggestion::suggestion_message(name, &KNOWN);
        eprintln!("{RED}Unknown demo '{name}'.\n{suggestion}Available demos are:");
        for d in KNOWN {
            eprintln!("\t- {d}");
        }
        eprintln!("{RESET}");
        return 1;
    }
    if let Err(e) = init_submode_config() {
        report_fatal_error(&e);
        return 1;
    }
    let base = crate::reference::download_base_url();
    let base = base.trim_end_matches('/');
    let url = format!("{base}/Demos/{name}.tar.gz");
    match crate::reference::download_expand_tar(&url, std::path::Path::new(".")) {
        Ok(()) => {
            println!("\nDemo downloaded to {name}");
            0
        }
        Err(e) => {
            report_fatal_error(&e);
            1
        }
    }
}

/// `--create-reference-pack ...` (`CreateReferencePackMode`): download/copy a genome (and optional
/// GTF/functional-map), build a bwa index and pack everything into a gzipped tar. Mirrors
/// `modeExec (CreateReferencePackMode ofile gen mgtf mfunc)`.
fn exec_create_reference_pack(
    output_name: &str,
    genome_url: &str,
    gtf_url: Option<&str>,
    functional_map_url: Option<&str>,
) -> i32 {
    if let Err(e) = init_submode_config() {
        report_fatal_error(&e);
        return 1;
    }
    // Diagnostics from `create_reference_pack` (the "Starting packaging..."/"Created..." lines) go
    // through the output layer, so initialise it at the default verbosity.
    let config = crate::configuration::global();
    output::init(Verbosity::Normal, false, false, config.color);
    match crate::reference::create_reference_pack(
        output_name,
        genome_url,
        gtf_url,
        functional_map_url,
    ) {
        Ok(()) => 0,
        Err(e) => {
            report_fatal_error(&e);
            1
        }
    }
}

/// Run `DefaultMode`: load → parse → version gate → type check → validate → interpret.
fn exec_default(opts: &RunOpts) -> i32 {
    // Install signal-driven removal of lock/temporary files before any worker threads are spawned,
    // so an interrupted run (Ctrl+C / SIGTERM) does not leave stale artifacts behind.
    crate::cleanup::install();
    // No script to run: print the usage message (to stderr) rather than the generic
    // fatal-error block, mirroring optparse-applicative's behavior on a missing argument. An
    // inline script (`-e/--script`) counts as a script source even without a positional.
    if opts.script.is_none() && opts.inline_script.is_none() {
        eprintln!("{}", crate::help_text());
        return 1;
    }
    match run_script(opts) {
        Ok(code) => code,
        // `NoErrorExit` is the "nothing to do" signal (e.g. the parallel module's `lock1`/
        // `run_for_all` finding every job finished or running). Its message is already printed at
        // the point it is raised, so — like Haskell's `NGError NoErrorExit -> exitSuccess` — we exit
        // 0 with no fatal-error banner.
        Err(e) if e.kind == crate::errors::NgErrorType::NoErrorExit => 0,
        Err(e) => {
            report_fatal_error(&e);
            1
        }
    }
}

/// Determine the execution mode (`CmdArgs.nglessArgs`). The sub-modes are each selected by a unique
/// long flag (`--print-path`/`--check-install`/`--install-reference-data`/`--download-file`/
/// `--download-demo`/`--create-reference-pack`); their presence is unambiguous, so we route on it
/// directly rather than reproducing optparse's `<|>` backtracking. Anything else is `DefaultMode`.
fn parse_mode(args: &[String]) -> NgResult<Mode> {
    let mask = option_mask(args);
    let flag = |name: &str| find_flag(args, &mask, name);
    if let Some(pos) = flag("--print-path") {
        // `--print-path` is a bare flag taking the EXEC name as the following argument (mirrors
        // `printPathArgs`'s positional `strArgument`).
        let exec = args
            .get(pos + 1)
            .cloned()
            .ok_or_else(|| NgError::script("--print-path requires an argument (EXEC)"))?;
        return Ok(Mode::PrintPath(exec));
    }
    if flag("--check-install").is_some() {
        let verbose = flag("--verbose").is_some();
        return Ok(Mode::CheckInstall { verbose });
    }
    if let Some(pos) = flag("--install-reference-data") {
        // The reference name is a positional argument (mirrors `installArgs`'s `strArgument REF`).
        let refname = args.get(pos + 1).cloned().ok_or_else(|| {
            NgError::script("--install-reference-data requires an argument (REF)")
        })?;
        return Ok(Mode::InstallReferenceData(refname));
    }
    if flag("--download-file").is_some() {
        // `--download-file` takes two named options, `--download-url` and `--local-file` (mirrors
        // `downloadFileArgs`'s two `strOption`s).
        let url = named_option(args, "--download-url")?;
        let local = named_option(args, "--local-file")?;
        return Ok(Mode::DownloadFile { url, local });
    }
    if let Some(pos) = flag("--download-demo") {
        // The demo name is a positional argument (mirrors `downloadDemoArgs`'s `strArgument`).
        let name = args
            .get(pos + 1)
            .cloned()
            .ok_or_else(|| NgError::script("--download-demo requires an argument (DEMO-NAME)"))?;
        return Ok(Mode::DownloadDemo(name));
    }
    if flag("--create-reference-pack").is_some() {
        // `--output-name`/`--genome-url` are required `strOption`s; `--gtf-url`/`--functional-map-url`
        // are optional (mirrors `createRefArgs`).
        let output_name = named_option(args, "--output-name")?;
        let genome_url = named_option(args, "--genome-url")?;
        let gtf_url = named_option_opt(args, "--gtf-url");
        let functional_map_url = named_option_opt(args, "--functional-map-url");
        return Ok(Mode::CreateReferencePack {
            output_name,
            genome_url,
            gtf_url,
            functional_map_url,
        });
    }
    Ok(Mode::Default(Box::new(parse_args(args)?)))
}

/// Print a fatal error in the same format as `runNGLessIO` in `Execs/Main.hs`: a context line, a
/// category line for the error type, then the (red) message followed by a colour reset.
fn report_fatal_error(e: &crate::errors::NgError) {
    use crate::errors::NgErrorType::*;
    const RED: &str = "\u{1b}[31m";
    const RESET: &str = "\u{1b}[0m";
    eprintln!("Exiting after fatal error while loading and running script");
    match e.kind {
        ShouldNotOccur => eprintln!(
            "Should Not Occur Error! This probably indicates a bug in ngless.\n\
             \tPlease get in touch with the authors with a description of how this happened.\n\
             \tIf possible run your script with the --trace flag and post the script and the resulting trace at\n\
             \t\thttps://github.com/ngless-toolkit/ngless/issues.\n"
        ),
        ScriptError => eprintln!("Script Error (there is likely an error in your script)"),
        DataError => eprintln!("Data Error (the input data did not conform to NGLess' expectations)"),
        SystemError => {
            eprintln!("System Error (NGLess was not able to access some necessary resource)")
        }
        _ => {}
    }
    if output::color_enabled() {
        eprintln!("{RED}{e}");
        eprintln!("{RESET}");
    } else {
        eprintln!("{e}");
        eprintln!();
    }
}

/// Expand clustered / attached-value short options into canonical separate tokens, mirroring
/// optparse-applicative: `-j4` → `-j 4`, `-nq` → `-n -q`, `-nj4` → `-n -j 4`. A short *flag*
/// (no value) lets parsing continue with the rest of the cluster; a short *value* option
/// consumes the rest of the cluster as its attached value (or, if the cluster ends there, the
/// following arg, which the main loop already picks up). Long options (`--…`), a bare `-`, and
/// non-option words pass through unchanged; an unknown short option is left as a `-<rest>` token
/// so the main loop reports it (`Invalid option …`).
fn expand_short_options(args: &[String]) -> Vec<String> {
    // Short options that take a value (consume the rest of the cluster / the next arg).
    const VALUE_OPTS: &[char] = &['e', 'j', 'o', 't', 'v', 'c'];
    // Short boolean flags (switches).
    const FLAG_OPTS: &[char] = &['n', 'q', 'p'];
    let mut out = Vec::with_capacity(args.len());
    for a in args {
        // Only single-dash clusters (`-x…`) need expanding; `--long`, a bare `-`, and plain words
        // are copied verbatim.
        if a.len() < 2 || !a.starts_with('-') || a.starts_with("--") {
            out.push(a.clone());
            continue;
        }
        let chars: Vec<char> = a[1..].chars().collect();
        let mut idx = 0;
        while idx < chars.len() {
            let c = chars[idx];
            if FLAG_OPTS.contains(&c) {
                out.push(format!("-{c}"));
                idx += 1;
            } else if VALUE_OPTS.contains(&c) {
                out.push(format!("-{c}"));
                let rest: String = chars[idx + 1..].iter().collect();
                if !rest.is_empty() {
                    out.push(rest);
                }
                break;
            } else {
                // Unknown short option: hand the remainder to the main loop to reject.
                let rest: String = chars[idx..].iter().collect();
                out.push(format!("-{rest}"));
                break;
            }
        }
    }
    out
}

fn parse_args(args: &[String]) -> NgResult<RunOpts> {
    let args = expand_short_options(args);
    let args = &args[..];
    let mut opts = RunOpts::default();
    let mut i = 0;
    while i < args.len() {
        let a = &args[i];
        match a.as_str() {
            "-n" | "--validate-only" => opts.validate_only = true,
            "-q" | "--quiet" => opts.quiet = true,
            "--trace" => opts.trace = true,
            "--no-trace" => opts.trace = false,
            "--subsample" => opts.subsample = true,
            // triSwitch flags: `--flag`/`--no-flag` set `Some(true)`/`Some(false)`; absent stays
            // `None` and falls through to the config value (mirrors `triSwitch`/`fromMaybe`).
            "--strict-threads" => opts.strict_threads = Some(true),
            "--no-strict-threads" => opts.strict_threads = Some(false),
            "--keep-temporary-files" => opts.keep_temporary_files = Some(true),
            "--no-keep-temporary-files" => opts.keep_temporary_files = Some(false),
            "--create-report" => opts.create_report = Some(true),
            "--no-create-report" => opts.create_report = Some(false),
            "-p" | "--print-last" => opts.print_last = true,
            "--experimental-features" => opts.experimental_features = true,
            "-e" | "--script" => {
                i += 1;
                opts.inline_script = Some(arg_value(args, i, a)?);
            }
            other if other.starts_with("--script=") => {
                opts.inline_script = Some(other["--script=".len()..].to_string());
            }
            "--color" => {
                i += 1;
                opts.color = Some(parse_color(&arg_value(args, i, a)?)?);
            }
            other if other.starts_with("--color=") => {
                opts.color = Some(parse_color(&other["--color=".len()..])?);
            }
            "--export-json" => {
                i += 1;
                opts.export_json = Some(arg_value(args, i, a)?);
            }
            other if other.starts_with("--export-json=") => {
                opts.export_json = Some(other["--export-json=".len()..].to_string());
            }
            other if other == "--export-cwl" || other.starts_with("--export-cwl=") => {
                return Err(NgError::script(
                    "--export-cwl has been removed: the CWL tool descriptions it generated were \
                     incomplete and did not follow the CWL specification.\n\
                     If you are interested in exporting NGLess scripts to CWL, please email us at \
                     ngless@googlegroups.com",
                ));
            }
            "-o" | "--html-report-directory" => {
                i += 1;
                opts.html_report_directory = Some(arg_value(args, i, a)?);
            }
            other if other.starts_with("--html-report-directory=") => {
                opts.html_report_directory =
                    Some(other["--html-report-directory=".len()..].to_string());
            }
            "-j" | "--jobs" | "--threads" => {
                i += 1;
                opts.n_threads = parse_jobs(&arg_value(args, i, a)?)?;
            }
            other if other.starts_with("--jobs=") => {
                opts.n_threads = parse_jobs(&other["--jobs=".len()..])?;
            }
            other if other.starts_with("--threads=") => {
                opts.n_threads = parse_jobs(&other["--threads=".len()..])?;
            }
            "--no-header" => opts.no_header = true,
            "-t" | "--temporary-directory" => {
                i += 1;
                opts.temp_dir = Some(arg_value(args, i, a)?);
            }
            "-v" | "--verbosity" => {
                i += 1;
                opts.verbosity = parse_verbosity(&arg_value(args, i, a)?)?;
            }
            other if other.starts_with("--verbosity=") => {
                opts.verbosity = parse_verbosity(&other["--verbosity=".len()..])?;
            }
            "--debug" => {
                i += 1;
                opts.debug = arg_value(args, i, a)?;
            }
            "--search-path" => {
                i += 1;
                opts.search_path.push(arg_value(args, i, a)?);
            }
            other if other.starts_with("--search-path=") => {
                opts.search_path
                    .push(other["--search-path=".len()..].to_string());
            }
            "-c" | "--config-file" => {
                i += 1;
                opts.config_files.push(arg_value(args, i, a)?);
            }
            other if other.starts_with("--config-file=") => {
                opts.config_files
                    .push(other["--config-file=".len()..].to_string());
            }
            "--index-path" => {
                i += 1;
                opts.index_path = Some(arg_value(args, i, a)?);
            }
            other if other.starts_with("--index-path=") => {
                opts.index_path = Some(other["--index-path=".len()..].to_string());
            }
            other if other.starts_with("--temporary-directory=") => {
                opts.temp_dir = Some(other["--temporary-directory=".len()..].to_string());
            }
            other if other.starts_with("--debug=") => {
                opts.debug = other["--debug=".len()..].to_string();
            }
            other if other.starts_with('-') && other != "-" => {
                // Unknown flag: error out, mirroring optparse-applicative (`-` alone is a valid
                // positional meaning STDIN, so it is *not* treated as a flag).
                let name = other.split('=').next().unwrap_or(other);
                let suggestion = if name.starts_with("--") {
                    crate::suggestion::suggestion_message(name, LONG_OPTIONS)
                } else {
                    String::new()
                };
                let suggestion = if suggestion.is_empty() {
                    String::new()
                } else {
                    format!(" {suggestion}")
                };
                return Err(NgError::script(format!(
                    "Invalid option `{other}'.{suggestion} Run `ngless --help` for the list of \
                     options."
                )));
            }
            _ => {
                if opts.script.is_none() {
                    opts.script = Some(a.clone());
                } else {
                    opts.extra_args.push(a.clone());
                }
            }
        }
        i += 1;
    }
    Ok(opts)
}

/// Parse a `--color` value (mirrors `parseColor`/`readColor`): `auto`/`no`/`yes`/`force`.
fn parse_color(s: &str) -> NgResult<ColorSetting> {
    match s {
        "auto" => Ok(ColorSetting::Auto),
        "no" => Ok(ColorSetting::No),
        "yes" | "force" => Ok(ColorSetting::Force),
        _ => Err(NgError::script(
            "Could not parse color option (valid options are 'auto', 'force', and 'no')",
        )),
    }
}

/// Parse a `-v/--verbosity` value (mirrors `readVerbosity`: `quiet`/`normal`/`full`).
fn parse_verbosity(s: &str) -> NgResult<Verbosity> {
    match s {
        "quiet" => Ok(Verbosity::Quiet),
        "normal" => Ok(Verbosity::Normal),
        "full" => Ok(Verbosity::Loud),
        other => Err(NgError::script(format!(
            "Cannot parse '{other}' as a verbosity (expected 'quiet', 'normal' or 'full')."
        ))),
    }
}

/// Emit the resolved configuration as `Debug`-level messages, mirroring `outputConfiguration`
/// (`Output.hs`). These are visible only under `--trace`. The strings reproduce Haskell's derived
/// `Show` for `Bool` (`True`/`False`), `ColorSetting` (`AutoColor`/`NoColor`/`ForceColor`) and
/// `Verbosity` (`Quiet`/`Normal`/`Loud`).
fn output_configuration(config: &crate::configuration::Configuration, opts: &RunOpts) {
    let color = match config.color {
        // For `AutoColor`, also report what the automatic resolution (terminal status + `NO_COLOR`)
        // decided, since the effective behaviour is not visible from the bare setting name.
        ColorSetting::Auto => {
            let resolved = if config.color.resolve() {
                "color"
            } else {
                "no color"
            };
            format!("AutoColor ({resolved})")
        }
        ColorSetting::No => "NoColor".to_string(),
        ColorSetting::Force => "ForceColor".to_string(),
    };
    // `--quiet` forces `Quiet`, mirroring `if quiet then Quiet else verbosity`.
    let verbosity = if opts.quiet {
        Verbosity::Quiet
    } else {
        opts.verbosity
    };
    let verbosity = match verbosity {
        Verbosity::Quiet => "Quiet",
        Verbosity::Normal => "Normal",
        Verbosity::Loud => "Loud",
    };
    let show_bool = |b: bool| if b { "True" } else { "False" };
    output::debug(0, "# Configuration");
    output::debug(
        0,
        &format!("\tdownload base URL: {}", config.download_base_url),
    );
    output::debug(
        0,
        &format!("\tglobal data directory: {}", config.global_data_directory),
    );
    output::debug(0, &format!("\tuser directory: {}", config.user_directory));
    output::debug(
        0,
        &format!("\tuser data directory: {}", config.user_data_directory),
    );
    output::debug(
        0,
        &format!("\ttemporary directory: {}", config.temporary_directory),
    );
    output::debug(
        0,
        &format!(
            "\tkeep temporary files: {}",
            show_bool(config.keep_temporary_files)
        ),
    );
    output::debug(
        0,
        &format!(
            "\tcreate report: {}",
            show_bool(config.create_report_directory)
        ),
    );
    // `nConfReportDirectory` has no config-file key; it is derived from the script source (or set
    // by `-o/--html-report-directory`). Report the value `resolve_report_directory` would produce.
    let report_dir = if let Some(dir) = &opts.html_report_directory {
        dir.clone()
    } else if opts.inline_script.is_some() {
        "INLINE_SCRIPT.output_ngless".to_string()
    } else {
        match opts.script.as_deref() {
            Some("-") | None => "STDIN.output_ngless".to_string(),
            Some(s) => format!("{s}.output_ngless"),
        }
    };
    output::debug(0, &format!("\treport directory: {report_dir}"));
    output::debug(0, &format!("\tcolor setting: {color}"));
    output::debug(
        0,
        &format!("\tprint header: {}", show_bool(config.print_header)),
    );
    output::debug(0, &format!("\tsubsample: {}", show_bool(opts.subsample)));
    output::debug(0, &format!("\tverbosity: {verbosity}"));
    if let Some(p) = &config.index_store_path {
        output::debug(0, &format!("\tindex storage path: {p}"));
    }
    output::debug(0, "\tsearch path:");
    for p in &config.search_path {
        output::debug(0, &format!("\t\t{p}"));
    }
}

/// Parse a `-j/--jobs`/`--threads` value (mirrors `NThreadsOpts`): `auto` resolves to the
/// detected CPU count; otherwise a positive integer. `0` is rejected.
fn parse_jobs(s: &str) -> NgResult<usize> {
    if s == "auto" {
        return Ok(std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(1));
    }
    match s.parse::<usize>() {
        Ok(n) if n >= 1 => Ok(n),
        _ => Err(NgError::script(format!(
            "Cannot parse '{s}' as a thread count (expected 'auto' or a positive integer)."
        ))),
    }
}

/// Read a script file as UTF-8 (mirrors the file/STDIN branches of `loadScript`). A bare `-` reads
/// the script from standard input. A leading byte-order mark (which some editors add) is skipped.
fn load_script_file(fname: &str) -> NgResult<String> {
    use crate::errors::NgErrorType::SystemError;
    let bytes = if fname == "-" {
        use std::io::Read;
        let mut b = Vec::new();
        std::io::stdin().read_to_end(&mut b).map_err(|e| {
            NgError::new(
                SystemError,
                format!("Could not read script from STDIN: {e}"),
            )
        })?;
        b
    } else {
        std::fs::read(fname)
            .map_err(|e| NgError::new(SystemError, format!("Could not read {fname}: {e}")))?
    };
    script_text(fname, bytes)
}

/// Decode a script's bytes. Invalid UTF-8 is an error in the script (most likely, it is not a
/// script at all), reported with the line where it occurs.
fn script_text(fname: &str, bytes: Vec<u8>) -> NgResult<String> {
    let bytes = match bytes.strip_prefix(b"\xef\xbb\xbf") {
        Some(rest) => rest.to_vec(),
        None => bytes,
    };
    String::from_utf8(bytes).map_err(|e| {
        let valid = e.utf8_error().valid_up_to();
        let bytes = e.as_bytes();
        let line = 1 + bytes[..valid].iter().filter(|&&b| b == b'\n').count();
        let hint = if bytes.starts_with(&[0x1f, 0x8b]) {
            " It looks like a gzip-compressed file."
        } else {
            " Is it really an NGLess script?"
        };
        NgError::script(format!(
            "The script '{fname}' is not valid UTF-8 text (line {line}).{hint}"
        ))
    })
}

fn arg_value(args: &[String], idx: usize, flag: &str) -> NgResult<String> {
    args.get(idx)
        .cloned()
        .ok_or_else(|| NgError::script(format!("Option {flag} requires a value")))
}

fn run_script(opts: &RunOpts) -> NgResult<i32> {
    // The export modes are gated on `--experimental-features` (mirrors the gate at the top of
    // `modeExec DefaultMode`: its *only* effect in Haskell).
    if !opts.experimental_features {
        if opts.export_json.is_some() {
            return Err(NgError::script(
                "The use of --export-json requires the --experimental-features flag\n\
                 This feature may change at any time.\n",
            ));
        }
    }
    // Build the configuration in the three Haskell steps (`initConfiguration`): environment
    // defaults (`guessConfiguration`), config files (`readConfigFiles`), then command-line
    // overrides (`updateConfigurationOpts`). The triSwitch flags can turn an option on *or* off; an
    // absent flag (`None`) falls through to the config-file value (mirrors `fromMaybe`).
    let mut config = crate::configuration::read_config_files(&opts.config_files)?;
    if let Some(b) = opts.keep_temporary_files {
        config.keep_temporary_files = b;
    }
    // `--create-report`/`--no-create-report` override the config `create-report` key (mirrors the
    // `createReportDirectory` triSwitch); `None` falls through to the config value, except that an
    // inline script (`-e/--script`) defaults to *no* report (writing an HTML report directory for a
    // throwaway one-liner is rarely wanted). An explicit `--create-report` or `-o/--html-report-
    // directory` still forces one.
    if let Some(b) = opts.create_report {
        config.create_report_directory = b;
    } else if opts.inline_script.is_some() && opts.html_report_directory.is_none() {
        config.create_report_directory = false;
    }
    if let Some(b) = opts.strict_threads {
        config.strict_threads = b;
    }
    if let Some(t) = &opts.temp_dir {
        config.temporary_directory = t.clone();
    }
    if !opts.search_path.is_empty() {
        config.search_path = opts.search_path.clone();
    }
    if opts.index_path.is_some() {
        config.index_store_path = opts.index_path.clone();
    }
    // `--color` overrides the config-file `color` key (mirrors `color <|> nConfColor`). An absent
    // flag (`None`) falls through to the config value.
    if let Some(c) = opts.color {
        config.color = c;
    }
    // `--no-header` also disables the banner (mirrors `nConfPrintHeader && not no_header`), and so
    // does quiet verbosity (`-q/--quiet` or `-v quiet`). In Haskell, quiet verbosity only silenced
    // the messages on stderr, and the banner was still printed (to stdout).
    if opts.no_header || opts.quiet || opts.verbosity == Verbosity::Quiet {
        config.print_header = false;
    }
    // Publish the resolved configuration process-globally so the download/data-directory helpers
    // (`crate::reference`) read the config-file values (mirrors the global `nglConfiguration`).
    crate::configuration::init_global(config.clone());

    // Configure the global output layer before any diagnostics are emitted (mirrors building
    // `nglConfiguration` from the parsed args). `--quiet` overrides `-v`; `--trace` forces the
    // highest verbosity; `color` comes from the config file.
    output::init(opts.verbosity, opts.quiet, opts.trace, config.color);
    // Dump the resolved configuration as `Debug`-level messages (shown only under `--trace`),
    // mirroring `outputConfiguration` in `Output.hs`.
    output_configuration(&config, &opts);
    // `n_threads == 0` means the flag was not given: default to a single thread (the Haskell
    // default), which keeps output byte-for-byte reproducible unless the user opts in.
    let n_threads = if opts.n_threads == 0 {
        1
    } else {
        opts.n_threads
    };
    crate::parallel::init(n_threads, config.strict_threads);

    // Determine the script source (mirrors `loadScript` + the `(fname, reqversion)` split in
    // `modeExec DefaultMode`): an inline script (`-e/--script`) is named `"inline"` and carries no
    // version requirement; a file (or `-` for STDIN) is read as UTF-8 and *does* require a version
    // declaration.
    let (fname, text, req_version) = match &opts.inline_script {
        Some(src) => ("inline".to_string(), src.clone(), false),
        None => {
            let fname = opts
                .script
                .as_ref()
                .ok_or_else(|| NgError::script("No script file provided."))?;
            (fname.clone(), load_script_file(fname)?, true)
        }
    };

    let mut script = crate::parser::parse_ngless(&fname, req_version, &text)?;
    // An inline script may import modules without declaring a version: it uses the current one.
    if let Some(header) = script.header.as_mut() {
        if header.version.is_empty() {
            header.version = format!("{}.{}", LANGUAGE_VERSION.major, LANGUAGE_VERSION.minor);
        }
    }

    // `-p/--print-last`: wrap the last statement in `write(<expr>, ofile=STDOUT)`, mirroring
    // `wrapPrint` applied right after `parsengless`. Done before type-checking so the injected
    // `write` is type-checked, validated and seen by `uses_STDOUT` (header suppression).
    if opts.print_last {
        crate::transform::wrap_print(&mut script.body).map_err(NgError::script)?;
    }

    // Version gate. This build implements a single language version (`LANGUAGE_VERSION`, "1.7").
    // A script must declare exactly that version; anything else (including the older "1.6") is a
    // hard error. An inline script without a version declaration defaults to the current version;
    // a file always has a header (required when parsing).
    let version = match &script.header {
        Some(header) => {
            let declared = parse_version(&header.version).ok_or_else(|| {
                NgError::script(format!(
                    "Could not parse ngless version '{}'.",
                    header.version
                ))
            })?;
            if declared != LANGUAGE_VERSION {
                return Err(NgError::script(format!(
                    "Script declares ngless version \"{}\", but this build implements only ngless \"{}.{}\".\n\
                     Update the version statement (see the list of language changes at \
                     https://ngless.readthedocs.io/en/latest/backwards.html), or install a matching \
                     ngless build.",
                    header.version, LANGUAGE_VERSION.major, LANGUAGE_VERSION.minor
                )));
            }
            LANGUAGE_VERSION
        }
        None => LANGUAGE_VERSION,
    };
    // The module imports (empty for an inline script with no header).
    let modules: Vec<crate::ast::ModInfo> = script
        .header
        .as_ref()
        .map(|h| h.modules.clone())
        .unwrap_or_default();
    let temp_dir = std::path::PathBuf::from(&config.temporary_directory);

    // Gather the functions contributed by imported modules. Built-in standard modules
    // (`samtools`/`mocat`/...) are handled by `module_functions`; everything else is loaded as an
    // external YAML module (`Modules/<name>.ngm/<version>/module.yaml`).
    let mut extra_funcs = Vec::new();
    let mut external_modules = Vec::new();
    let mut constants: Vec<(String, NGLType)> = Vec::new();
    let mut constant_values = Vec::new();
    for m in &modules {
        // `motus` and `soap` are legacy standard modules that are no longer supported as *built-in*
        // (non-local) imports. A plain `import "motus"` aborts with a guidance error rather than
        // being loaded (mock module); `motus` mirrors StandardModules/Motus.hs, which — at any
        // version ≥1.4, i.e. every supported script — throws for the deprecated "1.0" wrapper and
        // points newer versions at the downloadable `motus.ngm`. `soap` (StandardModules/Soap.hs)
        // registered the long-obsolete SOAP mapper, which was never ported; we reject it up front.
        //
        // A `local import "motus"` is exempt: downloading the `motus.ngm` external module and
        // loading it with `local import` is now the recommended way to run motus, so those fall
        // through to the normal external-module loader below.
        if matches!(m, crate::ast::ModInfo::Import { .. }) {
            match m.name() {
                "motus" => {
                    return Err(NgError::script(if m.version() == "1.0" {
                        "motus module is not supported in NGLess 1.4 (it supported motus1 only and \
                     that is now very old; please see \
                     https://github.com/ngless-toolkit/ngless-contrib/tree/master/motus.ngm)"
                            .to_string()
                    } else {
                        "To use the motus module for newer versions, you need to download it and \
                     import it with 'local import'"
                            .to_string()
                    }));
                }
                "soap" => {
                    return Err(NgError::script(
                        "soap module is no longer supported (the SOAP mapper is very old and \
                         unmaintained; please use the 'bwa' or 'minimap2' mappers instead)"
                            .to_string(),
                    ));
                }
                _ => {}
            }
        }
        constants.extend(crate::modules::module_constants(m.name(), m.version()));
        constant_values.extend(crate::interpret::module_constant_values(
            m.name(),
            m.version(),
        ));
        // The `batch` module overrides the worker thread count from the batch scheduler's CPU
        // allotment at load time, superseding `--jobs` (mirrors the `setNumCapabilities` call in
        // StandardModules/Batch.hs, which runs while the module is loaded — after the command-line
        // thread count has been applied).
        if m.name() == "batch" {
            if let Some(ncpus) = crate::batch::get_ncpus() {
                crate::parallel::override_n_threads(ncpus);
            }
        }
        match crate::modules::module_functions(m.name(), m.version()) {
            Some(fs) => {
                // Internal/standard modules now track the ngless version: "1.7" is the canonical
                // version. Older versions still load (with the latest behaviour) but are deprecated.
                if m.version() != crate::modules::CURRENT_MODULE_VERSION {
                    output::warn(
                        0,
                        &format!(
                            "The built-in module \"{}\" is imported at version \"{}\". Going forward, \
                             internal modules track the ngless version; please update the import to \
                             version \"{}\".",
                            m.name(),
                            m.version(),
                            crate::modules::CURRENT_MODULE_VERSION,
                        ),
                    );
                }
                extra_funcs.extend(fs)
            }
            None => {
                // A plain (global) `import` is only allowed for known modules; local-only modules
                // must be brought in with `local import` (mirrors `loadModule`'s `isGlobalImport`
                // gate in `NGLess/ExternalModules.hs`).
                if matches!(m, crate::ast::ModInfo::Import { .. })
                    && !crate::external_modules::is_known_module(m.name())
                {
                    let known: Vec<&str> = crate::modules::STANDARD_MODULES
                        .iter()
                        .chain(crate::external_modules::KNOWN_MODULES.iter())
                        .copied()
                        .collect();
                    let suggestion = crate::suggestion::suggestion_message(m.name(), &known);
                    let suggestion = if suggestion.is_empty() {
                        String::new()
                    } else {
                        format!("\n\t{suggestion}")
                    };
                    return Err(NgError::script(format!(
                        "Module '{}' is not known.{suggestion}\n\tTo import local modules, use \
                         \"local import\"",
                        m.name(),
                    )));
                }
                let em = crate::external_modules::find_load(
                    m.name(),
                    m.version(),
                    &crate::interpret::data_directories(),
                )?;
                em.validate((version.major, version.minor), &temp_dir)?;
                extra_funcs.extend(em.functions_for_typecheck());
                external_modules.push(em);
            }
        }
    }

    if opts.debug == "ast" {
        for (lno, e) in &script.body {
            println!("{lno}: {e:?}");
        }
        return Ok(0);
    }

    // Type check, then validate.
    let typed = crate::types::checktypes(&script, &extra_funcs, &constants)?;
    let mut funcs = builtin_functions();
    funcs.extend(extra_funcs);
    let constant_names: Vec<String> = constants.iter().map(|(n, _)| n.clone()).collect();
    crate::validation::validate(&funcs, &constant_names, &typed)?;

    // IO validation (mirrors `validateIO`): eagerly check that input files exist, output
    // directories are writable, `map` references are known, and `count()` features are valid, so
    // these problems abort before any work is done. Runs before the citation header is printed,
    // matching Haskell's ordering.
    let module_reference_names: Vec<String> = external_modules
        .iter()
        .flat_map(|m| m.references.iter().map(|r| r.name().to_string()))
        .collect();
    crate::validation::validate_io(&funcs, &config.search_path, &typed, &module_reference_names)?;

    if opts.validate_only {
        if !opts.quiet {
            eprintln!("Script OK.");
        }
        return Ok(0);
    }

    // Fail before the run starts (rather than at the first temporary file, possibly after a long
    // computation) if the temporary directory is missing. Not checked by `-n`, as the script may
    // be validated on a different machine from where it runs.
    if !temp_dir.is_dir() {
        return Err(NgError::new(
            crate::errors::NgErrorType::SystemError,
            format!(
                "The temporary directory '{}' does not exist or is not a directory. It is set \
                 with `-t/--temporary-directory`, or with the `temporary-directory` key of the \
                 configuration file (the default is the system's temporary directory).",
                temp_dir.display()
            ),
        ));
    }

    // The run header is suppressed by `--no-header`/the config `print-header` key, or when the
    // script writes to STDOUT (mirrors `nConfPrintHeader` and `setQuiet` on `uses_STDOUT`).
    // Citations come from the script's imports, the loaded external modules and the tools its
    // calls select; they are printed in the header and also recorded in the run report.
    let module_citations: Vec<String> = external_modules
        .iter()
        .flat_map(|m| m.citations.iter().cloned())
        .collect();
    let citations = crate::citations::collect_citations(&typed, &module_citations);
    if config.print_header && !crate::validation::uses_stdout(&typed) {
        crate::citations::print_header(&citations);
    }

    // Capture the validated, pre-transform script: `--export-json` serialises it as the "original"
    // script (mirrors `writeScriptJSON jsoname sc transformed`, where `sc` is the validated — not
    // transformed — script).
    let original_script = if opts.export_json.is_some() {
        Some(typed.clone())
    } else {
        None
    };

    // Post-validation transforms (mirrors `Transform.transform`, run after `validate`). Inject
    // the `__hash` keyword argument into `write`/`collect` calls so `auto_comments=[{hash}]` can
    // report a content hash that is byte-identical to the Haskell build.
    let mut typed = typed;
    crate::transform::add_output_hash(
        &mut typed.body,
        (version.major, version.minor),
        &modules,
        &funcs,
    );
    // The parallel module contributes its own transform (`run_for_all`/`set_parallel_tag`/lock
    // hash). It runs after `add_output_hash`, mirroring Haskell's pre-transforms-then-module order.
    if let Some(parallel) = modules.iter().find(|m| m.name() == "parallel") {
        let include_for_all = crate::modules::parallel_includes_for_all(parallel.version());
        crate::transform::parallel_transform(&mut typed.body, include_for_all)
            .map_err(NgError::script)?;
    }
    // The samtools module's `sortOFormat` transform: when a `samtools_sort` result is only used in
    // a BAM `write`, inject `__output_bam=True` so the interpreter sorts straight to BAM (one pass,
    // one `@PG` line). A module transform, so it runs after `addOutputHash` and before `writeToMove`.
    if modules.iter().any(|m| m.name() == "samtools") {
        crate::transform::sort_oformat(&mut typed.body);
    }
    // `writeToMove`: mark `write()` calls whose input variable is dead afterwards with
    // `__can_move=True`, so the interpreter may move (rename) the backing temp file to the output
    // instead of copying it. First of the builtin transforms, before `addFileChecks`.
    crate::transform::write_to_move(&mut typed.body);
    // `preprocessFinalOutput`: when a preprocess result is only used by a movable `write()`, pass
    // the write's `ofile` to the preprocess so its temporary outputs are already compressed in the
    // final format and the write can move them instead of recompressing. Needs `__can_move`, so
    // it runs right after `writeToMove`. Output-neutral.
    crate::transform::preprocess_final_output(&mut typed.body);
    // `qcInPreprocess`: when a loaded read set is first used by a `preprocess`, defer its QC into
    // that preprocess (`__perform_qc=False` on the loader, `__input_qc=True` on the preprocess), so
    // the per-input-file QC statistics are computed once. A builtin transform, run after
    // `writeToMove` and before `ifLenDiscardSpecial`, matching Haskell's order. Output-neutral.
    typed.body = crate::transform::qc_in_preprocess(std::mem::take(&mut typed.body));
    // `ifLenDiscardSpecial`: rewrite `if len(read) <op> N: discard` inside preprocess blocks to the
    // `Optimized(LenThresholdDiscard ...)` fast path. A builtin transform, run after `writeToMove`
    // and before `addFileChecks`, matching Haskell's order. Output-neutral.
    crate::transform::if_len_discard_special(&mut typed.body);
    // `substrimReassign`: rewrite `read = substrim(read, min_quality=N)` inside preprocess blocks to
    // the `Optimized(SubstrimReassign ...)` fast path. A builtin transform, run after
    // `ifLenDiscardSpecial` and before `addFileChecks`, matching Haskell's order. Output-neutral.
    crate::transform::substrim_reassign(&mut typed.body);
    // Insert the floated `__check_ofile` calls (mirrors `addFileChecks`, a builtin transform that
    // runs after the module transforms). Done after output hashing so the inserted checks do not
    // affect the `{hash}`/`{script}` content hashes.
    typed.body = crate::transform::add_file_checks(std::mem::take(&mut typed.body), &funcs);
    // Insert the floated `__check_readset` calls (mirrors `addRSChecks`, a builtin transform that
    // runs after `addFileChecks` and before `addIndexChecks`). A `preprocess`ed read set's backing
    // FASTQ files are now verified readable right after the read set is bound. Done after output
    // hashing so the inserted checks do not affect hashes.
    typed.body = crate::transform::add_rs_checks(std::mem::take(&mut typed.body));
    // Insert the floated `__check_index_access` calls (mirrors `addIndexChecks`, a builtin transform
    // that runs after `addRSChecks`). A constant out-of-bounds index now fails early, right after
    // the array is assigned. Done after output hashing so the inserted checks do not affect hashes.
    typed.body = crate::transform::add_index_checks(std::mem::take(&mut typed.body));
    // Insert the floated `__check_count` calls (mirrors `addCountsCheck`, the last builtin transform,
    // run after `addIndexChecks`). When a `count(functional_map=...)` requests features that are not
    // columns of the map, this now fails early. Done after output hashing so the inserted checks do
    // not affect hashes.
    typed.body = crate::transform::add_counts_check(std::mem::take(&mut typed.body));

    // Export mode (gated on `--experimental-features`, checked above): serialise the script and
    // exit before interpretation, mirroring the `whenJust (exportJSON ...) $ ... exitSuccess` block
    // in `modeExec DefaultMode`. It gets both the original (validated) and transformed scripts.
    if let Some(original) = &original_script {
        if let Some(jsoname) = &opts.export_json {
            crate::export::write_script_json(jsoname, original, &typed)?;
            return Ok(0);
        }
    }

    // ARGV: for a file script, `[script_path, ...extra_args]`; for an inline script, just the
    // extra args (mirrors `nConfArgv`: `ScriptFilePath f -> f:extraArgs`, otherwise `extraArgs`).
    let mut argv = Vec::new();
    if opts.inline_script.is_none() {
        argv.push(fname.clone());
    }
    argv.extend(opts.extra_args.iter().cloned());

    // Active mappers (mirrors `ngleMappersActive`): bwa is always available; importing the
    // `minimap2` module activates that mapper. (`soap` would activate the SOAP mapper in Haskell,
    // but importing `soap` now aborts up front — see the module loop above.)
    let mut active_mappers = vec!["bwa".to_string()];
    for m in &modules {
        if m.name() == "minimap2" {
            active_mappers.push("minimap2".to_string());
        }
    }

    let report_data = crate::interpret::interpret(
        &typed.body,
        &temp_dir,
        config.keep_temporary_files,
        &text,
        &config.search_path,
        &argv,
        opts.subsample,
        external_modules,
        constant_values,
        active_mappers,
    )?;

    // Write the end-of-run HTML report (mirrors the `whenM (nConfCreateReportDirectory ...)` block
    // in Haskell's `modeExec DefaultMode`, run only on a successful `Right ()`). A failure to write
    // the report must not turn a successful run into a failure — the pipeline outputs are already
    // produced — so it is reported as a warning and the run still exits 0.
    if config.create_report_directory {
        // A `lock1`/`run_for_all` claim redirects the report into a per-sample `ngless-stats/...`
        // directory (mirrors the `nConfReportDirectory` override); otherwise use the default
        // `<script>.output_ngless` location.
        let report_dir = report_data
            .report_dir_override
            .clone()
            .unwrap_or_else(|| resolve_report_directory(opts, &fname));
        if let Err(e) = crate::report::write_report(
            std::path::Path::new(&report_dir),
            &fname,
            &text,
            &output::recorded_output(),
            &citations,
            &report_data.fq_stats,
            &report_data.map_stats,
        ) {
            output::warn(0, &format!("Could not write run report: {e}"));
        }
    }
    Ok(0)
}

/// Resolve the report output directory (ports the `html_odir` `case` in `Configuration.hs`):
/// `-o/--html-report-directory` wins; otherwise it is derived from the script source
/// (`<script>.output_ngless`, or the `STDIN`/`INLINE_SCRIPT` sentinels).
fn resolve_report_directory(opts: &RunOpts, fname: &str) -> String {
    if let Some(dir) = &opts.html_report_directory {
        return dir.clone();
    }
    if opts.inline_script.is_some() {
        "INLINE_SCRIPT.output_ngless".to_string()
    } else if fname == "-" {
        "STDIN.output_ngless".to_string()
    } else {
        format!("{fname}.output_ngless")
    }
}

fn parse_version(v: &str) -> Option<NGLVersion> {
    let (maj, rest) = split_digits(v);
    if maj.is_empty() || !rest.starts_with('.') {
        return None;
    }
    let (min, _) = split_digits(&rest[1..]);
    if min.is_empty() {
        return None;
    }
    Some(NGLVersion::new(maj.parse().ok()?, min.parse().ok()?))
}

fn split_digits(s: &str) -> (&str, &str) {
    let end = s.find(|c: char| !c.is_ascii_digit()).unwrap_or(s.len());
    (&s[..end], &s[end..])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn script_bytes_are_decoded_with_good_errors() {
        // A byte-order mark is skipped.
        assert_eq!(
            script_text("s.ngl", b"\xef\xbb\xbfx = 1\n".to_vec()).unwrap(),
            "x = 1\n"
        );
        let e = script_text("s.ngl", b"x = 1\n\xff\n".to_vec()).unwrap_err();
        assert_eq!(e.kind, crate::errors::NgErrorType::ScriptError);
        assert!(
            e.message.contains("not valid UTF-8 text (line 2)"),
            "{}",
            e.message
        );
        let e = script_text("s.ngl.gz", vec![0x1f, 0x8b, 0x08, 0xff]).unwrap_err();
        assert!(e.message.contains("gzip-compressed"), "{}", e.message);
    }

    fn expand(argv: &[&str]) -> Vec<String> {
        let args: Vec<String> = argv.iter().map(|s| s.to_string()).collect();
        expand_short_options(&args)
    }

    #[test]
    fn short_option_attached_value() {
        assert_eq!(expand(&["-j4"]), vec!["-j", "4"]);
        assert_eq!(expand(&["-vfull"]), vec!["-v", "full"]);
        assert_eq!(expand(&["-eprint(1)"]), vec!["-e", "print(1)"]);
    }

    #[test]
    fn short_option_separate_value_unchanged() {
        assert_eq!(expand(&["-j", "4"]), vec!["-j", "4"]);
    }

    #[test]
    fn short_flag_bundling() {
        assert_eq!(expand(&["-nq"]), vec!["-n", "-q"]);
        assert_eq!(expand(&["-np"]), vec!["-n", "-p"]);
        // A value option ends the cluster and swallows the remainder as its value.
        assert_eq!(expand(&["-nj4"]), vec!["-n", "-j", "4"]);
        // Trailing value option with no attached value falls through to the next arg.
        assert_eq!(expand(&["-nj", "4"]), vec!["-n", "-j", "4"]);
    }

    #[test]
    fn passthrough_tokens() {
        assert_eq!(expand(&["--jobs=4"]), vec!["--jobs=4"]);
        assert_eq!(expand(&["-"]), vec!["-"]);
        assert_eq!(expand(&["script.ngl"]), vec!["script.ngl"]);
    }

    #[test]
    fn unknown_short_option_preserved_for_error() {
        assert_eq!(expand(&["-x"]), vec!["-x"]);
        // Known flag then unknown: the unknown remainder is left as one token to be rejected.
        assert_eq!(expand(&["-nx"]), vec!["-n", "-x"]);
    }

    #[test]
    fn export_cwl_is_rejected_as_removed() {
        for args in [
            vec!["--export-cwl", "t.cwl", "s.ngl"],
            vec!["--export-cwl=t.cwl", "s.ngl"],
        ] {
            let args: Vec<String> = args.into_iter().map(String::from).collect();
            let err = parse_args(&args)
                .err()
                .expect("--export-cwl must be rejected");
            assert!(format!("{err:?}").contains("--export-cwl has been removed"));
        }
    }

    #[test]
    fn parse_short_jobs_attached() {
        let opts = parse_args(&["-j8".to_string(), "s.ngl".to_string()]).unwrap();
        assert_eq!(opts.n_threads, 8);
        assert_eq!(opts.script.as_deref(), Some("s.ngl"));
    }

    /// `ngless --quiet -n --script=<src>`, in-process (as the `validate` fuzz target runs it).
    fn validate_inline(src: &str) -> i32 {
        crate::run([
            "--quiet",
            "--no-create-report",
            "-n",
            &format!("--script={src}"),
        ])
    }

    #[test]
    fn validate_deeply_nested_scripts_does_not_crash() {
        // Nesting just below the parser's limit must make it through type checking and validation
        // (which recurse over the expression tree) without overflowing the stack, even in a debug
        // build on a test thread's small stack; beyond the limit, it is a script error.
        let n = crate::parser::MAX_NESTING - 10;
        for (depth, ok) in [(n, 0), (n * 40, 1)] {
            let parens = format!("x = {}1{}\nprint(x)", "(".repeat(depth), ")".repeat(depth));
            let lists = format!("x = {}1{}\nprint(x)", "[".repeat(depth), "]".repeat(depth));
            let chain = format!("x = 1{}\nprint(x)", " + 1".repeat(depth));
            let strs = format!("x = 'a'{}\nprint(x)", " + 'a'".repeat(depth));
            let nots = format!("x = {}True", "not ".repeat(depth));
            for src in [parens, chain, strs, nots] {
                assert_eq!(validate_inline(&src), ok);
            }
            // A nested list is not a valid `print` argument either way.
            assert_eq!(validate_inline(&lists), 1);
        }
    }

    fn strings(argv: &[&str]) -> Vec<String> {
        argv.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn option_mask_skips_option_values() {
        let mask = |argv: &[&str]| option_mask(&strings(argv));
        assert_eq!(mask(&["-e", "--version"]), vec![true, false]);
        assert_eq!(mask(&["-ne", "--help", "-V"]), vec![true, false, true]);
        assert_eq!(mask(&["-eprint(1)", "--version"]), vec![true, true]);
        // `-e-e`: the inline script `-e` is attached, so the next argument is an option again.
        assert_eq!(mask(&["-e-e", "--version"]), vec![true, true]);
        assert_eq!(mask(&["--script=--version", "--help"]), vec![true, true]);
        assert_eq!(
            mask(&["-o", "-V", "s.ngl", "-V"]),
            vec![true, false, true, true]
        );
        assert_eq!(
            mask(&["--print-path", "--check-install"]),
            vec![true, false]
        );
        assert_eq!(mask(&["-e"]), vec![true]);
    }

    #[test]
    fn option_values_are_not_taken_for_flags() {
        // The inline script used to be scanned for flags like any other argument.
        for flag in ["--version", "-V", "--help", "--date-short"] {
            assert_eq!(crate::run(["-n", "-q", "-e", flag]), 1, "{flag}");
        }
        for flag in ["--download-demo", "--check-install", "--print-path"] {
            match parse_mode(&strings(&["-e", flag, "x"])).unwrap() {
                Mode::Default(opts) => assert_eq!(opts.inline_script.as_deref(), Some(flag)),
                _ => panic!("`-e {flag}` was taken for the {flag} mode"),
            }
        }
        // Flags in option position still work anywhere on the command line.
        assert_eq!(crate::run(["-e", "1", "--version-short"]), 0);
        assert!(matches!(
            parse_mode(&strings(&["-q", "--print-path", "bwa"])).unwrap(),
            Mode::PrintPath(e) if e == "bwa"
        ));
        assert!(matches!(
            parse_mode(&strings(&["--download-file", "--download-url", "u", "--local-file", "--x"]))
                .unwrap(),
            Mode::DownloadFile { url, local } if url == "u" && local == "--x"
        ));
    }
}
