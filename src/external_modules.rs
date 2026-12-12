//! External YAML modules (`Modules/<name>.ngm/<version>/module.yaml`), mirroring
//! `NGLess/ExternalModules.hs`. An external module defines a set of NGLess functions that shell
//! out to executables, with their arguments encoded onto the command line.
//!
//! This module handles the data model, YAML loading (`find_load`), the function signatures
//! exposed to the type checker (`functions_for_typecheck`), and module validation (`validate`,
//! which runs the optional `init` command). The actual command execution lives in
//! `interpret.rs` (`execute_external_command`), since it needs interpreter state (temp dir,
//! search path, FASTQ concatenation).

use std::path::{Path, PathBuf};
use std::process::Command as ProcCommand;

use serde::Deserialize;

use crate::ast::{FuncName, NGLType};
use crate::errors::{NgError, NgErrorType, NgResult};
use crate::modules::{ArgCheck, ArgInformation, Function};

/// The kind of a command argument, mirroring the `atype` field.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ArgKind {
    Flag,
    Option,
    Int,
    Str,
    ReadSet,
    Counts,
    MappedReadSet,
    SequenceSet,
}

impl ArgKind {
    fn parse(s: &str) -> NgResult<ArgKind> {
        Ok(match s {
            "flag" => ArgKind::Flag,
            "option" => ArgKind::Option,
            "int" => ArgKind::Int,
            "str" => ArgKind::Str,
            "readset" => ArgKind::ReadSet,
            "counts" => ArgKind::Counts,
            "mappedreadset" => ArgKind::MappedReadSet,
            "sequenceset" => ArgKind::SequenceSet,
            other => {
                return Err(NgError::new(
                    NgErrorType::SystemError,
                    format!("unknown argument type {other}"),
                ))
            }
        })
    }

    fn ngltype(&self) -> NGLType {
        match self {
            ArgKind::Flag => NGLType::Bool,
            ArgKind::Option => NGLType::Symbol,
            ArgKind::Int => NGLType::Integer,
            ArgKind::Str => NGLType::String,
            ArgKind::ReadSet => NGLType::ReadSet,
            ArgKind::Counts => NGLType::Counts,
            ArgKind::MappedReadSet => NGLType::MappedReadSet,
            ArgKind::SequenceSet => NGLType::SequenceSet,
        }
    }
}

/// The base file type of a file-backed argument (mirrors `FileTypeBase`). Determines how the
/// interpreter materialises a `readset`/`mappedreadset`/`counts` value into a file for the module.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FileTypeBase {
    FastqSingle,  // "fq1"
    FastqPair,    // "fq2"
    FastqTriplet, // "fq3"
    Sam,          // "sam"
    Bam,          // "bam"
    SamOrBam,     // "sam_or_bam"
    Tsv,          // "tsv"
}

impl FileTypeBase {
    fn parse(s: &str) -> NgResult<FileTypeBase> {
        Ok(match s {
            "fq1" => FileTypeBase::FastqSingle,
            "fq2" => FileTypeBase::FastqPair,
            "fq3" => FileTypeBase::FastqTriplet,
            "sam" => FileTypeBase::Sam,
            "bam" => FileTypeBase::Bam,
            "sam_or_bam" => FileTypeBase::SamOrBam,
            "tsv" => FileTypeBase::Tsv,
            other => {
                return Err(NgError::new(
                    NgErrorType::SystemError,
                    format!("unknown file type '{other}'"),
                ))
            }
        })
    }
}

/// The `filetype`/`can_gzip`/`can_bzip2`/`can_stream` payload attached to a file-backed argument
/// (mirrors `FileType`). `can_gzip`/`can_bzip2` control whether a compressed input file is passed
/// through as-is or decompressed before being handed to the module command.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FileType {
    pub base: FileTypeBase,
    pub can_gzip: bool,
    pub can_bzip2: bool,
    pub can_stream: bool,
}

/// A default value for a command argument (mirrors `cargDef`).
#[derive(Clone, Debug)]
pub enum DefaultVal {
    Bool(bool),
    Sym(String),
    Int(i64),
    Str(String),
}

/// One command argument (mirrors `CommandArgument`/`ArgInformation`).
#[derive(Clone, Debug)]
pub struct CommandArg {
    pub name: String, // empty for `arg1`
    pub required: bool,
    pub kind: ArgKind,
    /// Allowed values for an `option` argument.
    pub allowed: Vec<String>,
    /// The default value, used when the argument is not supplied (mirrors `cargDef`).
    pub default: Option<DefaultVal>,
    /// For a `flag`/`option`, the command-line tokens emitted when it is true (`when-true`).
    pub when_true: Option<Vec<String>>,
    /// For a `str` argument, whether to expand `<...>` search-path placeholders.
    pub expand_searchpath: bool,
    /// For a `readset`/`counts`/`mappedreadset` argument, the declared file-type payload (mirrors
    /// the `FileInfo` command extra). `None` when the argument has no `filetype` field.
    pub file_info: Option<FileType>,
}

/// The return specification of a command (mirrors `CommandReturn`).
#[derive(Clone, Debug)]
pub struct CommandReturn {
    pub rtype: NGLType,
    pub name: String,
    pub extension: String,
}

/// A single NGLess function provided by an external module (mirrors `Command`).
#[derive(Clone, Debug)]
pub struct Command {
    pub ngl_name: String,
    pub arg0: String,
    pub arg1: CommandArg,
    pub additional: Vec<CommandArg>,
    pub ret: CommandReturn,
}

/// A reference database contributed by an external module (mirrors `ExternalReference`).
///
/// A `Direct` reference points at FASTA/GTF/functional-map files directly (a path relative to the
/// module directory, an absolute path, or a URL). A `Packaged` reference names an NGLess reference
/// pack that is downloaded and unpacked exactly like a builtin reference. These are consulted by
/// `crate::reference::ensure_data_present` when a `map`/`count` call names `reference=<name>`.
#[derive(Clone, Debug)]
pub enum ExternalReference {
    Direct {
        name: String,
        /// The module directory, used as the base for caching downloaded URL references.
        module_dir: PathBuf,
        /// FASTA file: a resolved local path or a URL.
        fa_file: String,
        /// Optional GTF/GFF annotation file: a resolved local path or a URL.
        gtf_file: Option<String>,
        /// Optional functional-map file: a resolved local path or a URL.
        map_file: Option<String>,
    },
    Packaged {
        name: String,
        name_version: String,
        url: String,
        has_gtf: bool,
        has_mapfile: bool,
    },
}

impl ExternalReference {
    /// The name by which this reference is requested in `reference=<name>` (mirrors `erefName` /
    /// `refName . refData`).
    pub fn name(&self) -> &str {
        match self {
            ExternalReference::Direct { name, .. } => name,
            ExternalReference::Packaged { name, .. } => name,
        }
    }
}

/// A loaded external module (mirrors `ExternalModule`).
#[derive(Clone, Debug)]
pub struct ExternalModule {
    pub name: String,
    pub version: String,
    pub dir: PathBuf,
    pub functions: Vec<Command>,
    pub references: Vec<ExternalReference>,
    pub min_ngless_version: Option<(i64, i64)>,
    pub min_version_reason: String,
    pub init_cmd: Option<String>,
    pub init_args: Vec<String>,
    pub citations: Vec<String>,
}

// --- raw YAML structures --------------------------------------------------

#[derive(Deserialize)]
struct RawModule {
    name: String,
    version: String,
    #[serde(rename = "min-ngless-version")]
    min_ngless_version: Option<RawMinVersion>,
    init: Option<RawInit>,
    #[serde(default)]
    functions: Vec<RawCommand>,
    #[serde(default)]
    references: Vec<RawReference>,
    citation: Option<String>,
    #[serde(default)]
    citations: Vec<String>,
}

#[derive(Deserialize)]
struct RawReference {
    rtype: Option<String>,
    name: String,
    #[serde(rename = "fasta-file")]
    fasta_file: Option<String>,
    #[serde(rename = "gtf-file")]
    gtf_file: Option<String>,
    #[serde(rename = "map-file")]
    map_file: Option<String>,
    #[serde(rename = "name-version")]
    name_version: Option<String>,
    url: Option<String>,
    #[serde(rename = "has-gtf", default)]
    has_gtf: bool,
    #[serde(rename = "has-mapfile", default)]
    has_mapfile: bool,
}

impl RawReference {
    /// Convert a raw YAML reference, resolving relative file paths against the module directory
    /// (mirrors `FromJSON ExternalReference` + `addPathToRef`).
    fn convert(self, dir: &Path) -> NgResult<ExternalReference> {
        match self.rtype.as_deref() {
            Some("packaged") => {
                let name_version = self.name_version.ok_or_else(|| {
                    NgError::script(
                        "Error in module.yaml: packaged reference is missing 'name-version'",
                    )
                })?;
                // Both name the directory the pack is installed in (`<name>-<name-version>`).
                for (key, value) in [("name", &self.name), ("name-version", &name_version)] {
                    if value.is_empty()
                        || value == "."
                        || value == ".."
                        || value.contains(['/', '\\'])
                    {
                        return Err(NgError::script(format!(
                            "Error in module.yaml: invalid '{key}' for packaged reference: \
                             '{value}' (it must be non-empty and cannot contain path separators)"
                        )));
                    }
                }
                Ok(ExternalReference::Packaged {
                    name: self.name,
                    name_version,
                    url: self.url.ok_or_else(|| {
                        NgError::script("Error in module.yaml: packaged reference is missing 'url'")
                    })?,
                    has_gtf: self.has_gtf,
                    has_mapfile: self.has_mapfile,
                })
            }
            _ => {
                let fa_file = self.fasta_file.ok_or_else(|| {
                    NgError::script("Error in module.yaml: reference is missing 'fasta-file'")
                })?;
                Ok(ExternalReference::Direct {
                    name: self.name,
                    module_dir: dir.to_path_buf(),
                    fa_file: resolve_ref_path(dir, &fa_file),
                    gtf_file: self.gtf_file.map(|p| resolve_ref_path(dir, &p)),
                    map_file: self.map_file.map(|p| resolve_ref_path(dir, &p)),
                })
            }
        }
    }
}

/// Resolve a reference file path against the module directory (mirrors `addPathToRef`'s `ma`): an
/// absolute path or a URL is left as-is, otherwise it is joined onto the module directory.
fn resolve_ref_path(dir: &Path, p: &str) -> String {
    if Path::new(p).is_absolute() || crate::reference::is_url(p) {
        p.to_string()
    } else {
        dir.join(p).to_string_lossy().into_owned()
    }
}

#[derive(Deserialize)]
struct RawMinVersion {
    #[serde(rename = "min-version")]
    min_version: String,
    reason: String,
}

#[derive(Deserialize)]
struct RawInit {
    init_cmd: String,
    #[serde(default)]
    init_args: Vec<String>,
}

#[derive(Deserialize)]
struct RawCommand {
    #[serde(rename = "nglName")]
    ngl_name: String,
    arg0: String,
    arg1: RawArg,
    #[serde(default)]
    additional: Vec<RawArg>,
    #[serde(rename = "return")]
    ret: Option<RawReturn>,
}

#[derive(Deserialize)]
struct RawArg {
    #[serde(default)]
    name: String,
    #[serde(default)]
    required: bool,
    atype: String,
    #[serde(default)]
    allowed: Vec<String>,
    #[serde(default)]
    def: Option<serde_yaml::Value>,
    #[serde(rename = "when-true", default)]
    when_true: Option<serde_yaml::Value>,
    #[serde(rename = "expand_searchpath", default)]
    expand_searchpath: bool,
    #[serde(default)]
    filetype: Option<String>,
    #[serde(rename = "can_gzip", default)]
    can_gzip: bool,
    #[serde(rename = "can_bzip2", default)]
    can_bzip2: bool,
    #[serde(rename = "can_stream", default)]
    can_stream: bool,
}

#[derive(Deserialize)]
struct RawReturn {
    rtype: String,
    #[serde(default)]
    name: String,
    #[serde(default)]
    extension: String,
}

impl RawArg {
    fn convert(self) -> NgResult<CommandArg> {
        let kind = ArgKind::parse(&self.atype)?;
        let when_true = self.when_true.map(value_to_strings);
        let default = self.def.and_then(|v| default_for(&kind, v));
        // The `FileInfo` payload only applies to file-backed arguments and only when a `filetype`
        // is declared (mirrors `Aeson.parseJSON <|> return Nothing`, where the parse fails and
        // falls back to `Nothing` if the `filetype` key is absent).
        let file_info = match kind {
            ArgKind::ReadSet | ArgKind::Counts | ArgKind::MappedReadSet => match &self.filetype {
                Some(ft) => Some(FileType {
                    base: FileTypeBase::parse(ft)?,
                    can_gzip: self.can_gzip,
                    can_bzip2: self.can_bzip2,
                    can_stream: self.can_stream,
                }),
                None => None,
            },
            _ => None,
        };
        Ok(CommandArg {
            name: self.name,
            required: self.required,
            allowed: self.allowed,
            expand_searchpath: self.expand_searchpath,
            when_true,
            default,
            file_info,
            kind,
        })
    }
}

/// Interpret a YAML `def` value according to the argument kind.
fn default_for(kind: &ArgKind, v: serde_yaml::Value) -> Option<DefaultVal> {
    match kind {
        ArgKind::Flag => v.as_bool().map(DefaultVal::Bool),
        ArgKind::Option => v.as_str().map(|s| DefaultVal::Sym(s.to_string())),
        ArgKind::Int => v.as_i64().map(DefaultVal::Int),
        ArgKind::Str => v.as_str().map(|s| DefaultVal::Str(s.to_string())),
        _ => None,
    }
}

/// A `when-true` value may be a single string or a list of strings.
fn value_to_strings(v: serde_yaml::Value) -> Vec<String> {
    match v {
        serde_yaml::Value::String(s) => vec![s],
        serde_yaml::Value::Sequence(seq) => seq
            .into_iter()
            .filter_map(|e| e.as_str().map(|s| s.to_string()))
            .collect(),
        _ => Vec::new(),
    }
}

fn ret_ngltype(s: &str) -> NgResult<NGLType> {
    Ok(match s {
        "void" => NGLType::Void,
        "counts" => NGLType::Counts,
        "readset" => NGLType::ReadSet,
        "mappedreadset" => NGLType::MappedReadSet,
        "sequenceset" => NGLType::SequenceSet,
        other => {
            return Err(NgError::new(
                NgErrorType::SystemError,
                format!("Cannot parse unknown type '{other}'"),
            ))
        }
    })
}

fn parse_min_version(s: &str) -> Option<(i64, i64)> {
    let mut it = s.split('.');
    let maj = it.next()?.parse().ok()?;
    let min = it.next().unwrap_or("0").parse().ok()?;
    Some((maj, min))
}

impl ExternalModule {
    fn from_raw(raw: RawModule, dir: PathBuf) -> NgResult<ExternalModule> {
        let mut functions = Vec::new();
        for rc in raw.functions {
            let ret = match rc.ret {
                None => CommandReturn {
                    rtype: NGLType::Void,
                    name: String::new(),
                    extension: String::new(),
                },
                Some(r) => {
                    let rtype = ret_ngltype(&r.rtype)?;
                    CommandReturn {
                        rtype,
                        name: r.name,
                        extension: r.extension,
                    }
                }
            };
            let additional = rc
                .additional
                .into_iter()
                .map(RawArg::convert)
                .collect::<NgResult<Vec<_>>>()?;
            functions.push(Command {
                ngl_name: rc.ngl_name,
                arg0: rc.arg0,
                arg1: rc.arg1.convert()?,
                additional,
                ret,
            });
        }
        let (min_ngless_version, min_version_reason) = match raw.min_ngless_version {
            Some(mv) => (parse_min_version(&mv.min_version), mv.reason),
            None => (None, String::new()),
        };
        let (init_cmd, init_args) = match raw.init {
            Some(i) => (Some(i.init_cmd), i.init_args),
            None => (None, Vec::new()),
        };
        let references = raw
            .references
            .into_iter()
            .map(|r| r.convert(&dir))
            .collect::<NgResult<Vec<_>>>()?;
        let mut citations = raw.citation.map(|c| vec![c]).unwrap_or_default();
        citations.extend(raw.citations);
        Ok(ExternalModule {
            name: raw.name,
            version: raw.version,
            dir,
            functions,
            references,
            min_ngless_version,
            min_version_reason,
            init_cmd,
            init_args,
            citations,
        })
    }

    /// The function signatures exposed to the type checker (mirrors `asFunction`).
    pub fn functions_for_typecheck(&self) -> Vec<Function> {
        self.functions
            .iter()
            .map(|c| Function {
                name: FuncName(c.ngl_name.clone()),
                arg_type: Some(c.arg1.kind.ngltype()),
                arg_checks: Vec::new(),
                ret_type: c.ret.rtype.clone(),
                kwargs: c.additional.iter().map(arg_information).collect(),
                allows_auto_comprehension: false,
                checks: Vec::new(),
            })
            .collect()
    }

    pub fn find_command(&self, name: &str) -> Option<&Command> {
        self.functions.iter().find(|c| c.ngl_name == name)
    }

    /// Attempt to find bugs in the module definition (mirrors `checkSyntax`): `arg1` may not carry
    /// a `name`, each `additional` argument must be named, and every file-typed argument must use a
    /// legal `atype`/`filetype` combination.
    fn check_syntax(&self) -> NgResult<()> {
        for f in &self.functions {
            if !f.arg1.name.is_empty() {
                return Err(NgError::script(
                    "Error in module.yaml: `arg1` cannot have a 'name' attribute",
                ));
            }
            check_arg_types(&f.arg1)?;
            for a in &f.additional {
                if a.name.is_empty() {
                    return Err(NgError::script(
                        "Error in module.yaml: `additional` argument is missing a name",
                    ));
                }
                check_arg_types(a)?;
            }
        }
        Ok(())
    }

    /// Validate the module and run its `init` command, if any (mirrors `validateModule`).
    pub fn validate(&self, ngless_version: (i64, i64), temp_dir: &Path) -> NgResult<()> {
        self.check_syntax()?;
        if let Some(minv) = self.min_ngless_version {
            if minv > ngless_version {
                return Err(NgError::script(format!(
                    "Current NGLess version is too old for loading module '{}'.\n\
                     Version {}.{} is required.\nReason: {}",
                    self.name, minv.0, minv.1, self.min_version_reason
                )));
            }
        }
        if let Some(init) = &self.init_cmd {
            let exe = self.dir.join(init);
            let output = ProcCommand::new(&exe)
                .args(&self.init_args)
                .envs(module_env(&self.dir, temp_dir))
                .output()
                .map_err(|e| {
                    NgError::new(
                        NgErrorType::SystemError,
                        format!(
                            "Error loading module {}: could not run {init}: {e}",
                            self.name
                        ),
                    )
                })?;
            if !output.status.success() {
                return Err(NgError::new(
                    NgErrorType::SystemError,
                    format!(
                        "Error loading module {} (init command {init} failed)\n\tstdout='{}'\n\tstderr='{}'",
                        self.name,
                        String::from_utf8_lossy(&output.stdout),
                        String::from_utf8_lossy(&output.stderr)
                    ),
                ));
            }
        }
        Ok(())
    }
}

/// Check that a file-typed argument uses a legal `atype`/`filetype` combination (mirrors
/// `checkArgsTypes` + `legalNGLTypeFileTypeCombos`). Arguments without a `filetype` payload pass.
fn check_arg_types(a: &CommandArg) -> NgResult<()> {
    if let Some(ft) = &a.file_info {
        let legal = matches!(
            (&a.kind, &ft.base),
            (ArgKind::ReadSet, FileTypeBase::FastqSingle)
                | (ArgKind::ReadSet, FileTypeBase::FastqPair)
                | (ArgKind::ReadSet, FileTypeBase::FastqTriplet)
                | (ArgKind::MappedReadSet, FileTypeBase::Sam)
                | (ArgKind::MappedReadSet, FileTypeBase::Bam)
                | (ArgKind::MappedReadSet, FileTypeBase::SamOrBam)
                | (ArgKind::Counts, FileTypeBase::Tsv)
        );
        if !legal {
            return Err(NgError::script(
                "Illegal combination of options for atype/filetype",
            ));
        }
    }
    Ok(())
}

/// Build the `ArgInformation` for the type checker from a command argument.
fn arg_information(a: &CommandArg) -> ArgInformation {
    let checks = if a.kind == ArgKind::Option && !a.allowed.is_empty() {
        vec![ArgCheck::Symbol(a.allowed.clone())]
    } else {
        Vec::new()
    };
    ArgInformation {
        name: a.name.clone(),
        required: a.required,
        atype: a.kind.ngltype(),
        checks,
    }
}

/// Environment variables exposed to module processes (mirrors `nglessEnv`).
pub fn module_env(module_dir: &Path, temp_dir: &Path) -> Vec<(String, String)> {
    let tmp = temp_dir.to_string_lossy().into_owned();
    let mut env = vec![
        (
            "NGLESS_MODULE_DIR".to_string(),
            module_dir.to_string_lossy().into_owned(),
        ),
        (
            // Mirrors `getNumCapabilities` in Haskell's `nglessEnv`: the configured worker thread
            // count (`--jobs`/`--threads`, possibly overridden by the `batch` module), not a
            // hard-coded 1.
            "NGLESS_NR_CORES".to_string(),
            crate::parallel::n_threads().to_string(),
        ),
        ("TMPDIR".to_string(), tmp.clone()),
        ("TMP".to_string(), tmp.clone()),
        ("TEMPDIR".to_string(), tmp.clone()),
        ("TEMP".to_string(), tmp),
    ];
    if let Ok(exe) = std::env::current_exe() {
        env.push((
            "NGLESS_NGLESS_BIN".to_string(),
            exe.to_string_lossy().into_owned(),
        ));
    }
    env
}

/// Modules that NGLess knows how to fetch from the download server (mirrors `knownModules` in
/// `NGLess/Modules.hs`). A plain (global) `import` is only allowed for these; any other name must be
/// brought in with `local import`. When one of these is requested but not present locally,
/// `find_load` auto-downloads it.
pub const KNOWN_MODULES: &[&str] = &[
    "example-cmd",
    "gmgc",
    "igc",
    "om-rgc",
    "DogGutCatalog",
    "MouseGutCatalog",
    "PigGutCatalog",
    "specI",
    "motus",
];

/// Whether `name` is a known (downloadable, globally importable) module.
pub fn is_known_module(name: &str) -> bool {
    KNOWN_MODULES.contains(&name)
}

/// Download a known external module into the user data directory (mirrors `downloadModule`). Returns
/// the module directory (`<user-data>/Modules/<name>.ngm/<version>`).
///
/// The archive (laid out as `Modules/<name>.ngm/<version>/...`) is unpacked into a private staging
/// directory, checked for `module.yaml`, and only that module directory is published, atomically,
/// under a per-module lock. Concurrent downloads of the same module wait for each other; downloads
/// of different modules no longer share any archive or temporary path, and a failed download never
/// leaves a partial module behind. Other archive content outside the module directory is ignored.
fn download_module(name: &str, version: &str) -> NgResult<PathBuf> {
    // The version goes into the download URL: only download plain version strings (such as
    // `1.0`), never one that would need escaping.
    let downloadable = version
        .chars()
        .all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '-' | '+'))
        && !version.starts_with('.');
    if !downloadable {
        return Err(NgError::script(format!(
            "Module '{name}' version '{version}' was not found, and that is not a version that \
             can be downloaded (a version contains only letters, digits, and '.', '_', '-' or '+')."
        )));
    }
    let data_dir = crate::reference::user_data_directory().ok_or_else(|| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Cannot download module '{name}': no user data directory is configured."),
        )
    })?;
    let nameversion = Path::new(&format!("{name}.ngm")).join(version);
    let destdir = data_dir.join("Modules").join(&nameversion);
    let base_url = crate::reference::download_base_url();
    let url = format!(
        "{}/Modules/{}.tar.gz",
        base_url.trim_end_matches('/'),
        nameversion.to_string_lossy()
    );
    use crate::reference::{download_lock_parameters, download_to_staging, publish_dir};
    crate::lockfile::with_lock_file_guard(download_lock_parameters(&destdir), |lock| {
        // Another process may have installed it while we waited for the lock.
        if destdir.join("module.yaml").is_file() {
            return Ok(());
        }
        let staging = download_to_staging(&url, &data_dir.join("Modules"))?;
        let staged = staging.path().join("Modules").join(&nameversion);
        if !staged.join("module.yaml").is_file() {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!(
                    "Module archive downloaded from {url} does not contain '{}'.",
                    Path::new("Modules")
                        .join(&nameversion)
                        .join("module.yaml")
                        .display()
                ),
            ));
        }
        lock.verify()?;
        publish_dir(&staged, &destdir)
    })?;
    Ok(destdir)
}

/// Load a module from a directory containing `module.yaml`, checking the version is compatible.
fn load_from_dir(name: &str, version: &str, dir: PathBuf) -> NgResult<ExternalModule> {
    let yaml = dir.join("module.yaml");
    let text = std::fs::read_to_string(&yaml).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not read module file {}: {e}", yaml.display()),
        )
    })?;
    // A malformed module file is an error in the module (as a script error is in the script),
    // not a failure to access a resource.
    let raw: RawModule = serde_yaml::from_str(&text).map_err(|e| {
        NgError::script(format!(
            "Could not load module file {}. Error was `{e}`",
            yaml.display()
        ))
    })?;
    if let Ok(value) = serde_yaml::from_str::<serde_yaml::Value>(&text) {
        for key in unknown_module_keys(&value) {
            crate::output::warn(
                0,
                &format!(
                    "Unknown key '{key}' in module file {} (it is ignored).",
                    yaml.display()
                ),
            );
        }
    }
    let module = ExternalModule::from_raw(raw, dir)?;
    check_compatible(name, version, &module)?;
    Ok(module)
}

/// Keys of a `module.yaml` that the loader does not know (and so ignores), as `path.to.key`. Such a
/// key is most likely a typo (`functionz:`), which would otherwise only show up later as, e.g., an
/// unknown function.
fn unknown_module_keys(v: &serde_yaml::Value) -> Vec<String> {
    const MODULE: &[&str] = &[
        "name",
        "version",
        "min-ngless-version",
        "init",
        "functions",
        "references",
        "citation",
        "citations",
    ];
    const MIN_VERSION: &[&str] = &["min-version", "reason"];
    const INIT: &[&str] = &["init_cmd", "init_args"];
    const FUNCTION: &[&str] = &["nglName", "arg0", "arg1", "additional", "return"];
    const ARG: &[&str] = &[
        "name",
        "required",
        "atype",
        "allowed",
        "def",
        "when-true",
        "expand_searchpath",
        "filetype",
        "can_gzip",
        "can_bzip2",
        "can_stream",
    ];
    const RETURN: &[&str] = &["rtype", "name", "extension"];
    const REFERENCE: &[&str] = &[
        "rtype",
        "name",
        "fasta-file",
        "gtf-file",
        "map-file",
        "name-version",
        "url",
        "has-gtf",
        "has-mapfile",
    ];
    fn check(v: &serde_yaml::Value, known: &[&str], path: &str, out: &mut Vec<String>) {
        if let Some(m) = v.as_mapping() {
            for k in m.keys().filter_map(|k| k.as_str()) {
                if !known.contains(&k) {
                    out.push(format!("{path}{k}"));
                }
            }
        }
    }
    fn items(v: &serde_yaml::Value, key: &str) -> Vec<serde_yaml::Value> {
        v.get(key)
            .and_then(|x| x.as_sequence())
            .cloned()
            .unwrap_or_default()
    }
    let mut out = Vec::new();
    check(v, MODULE, "", &mut out);
    if let Some(mv) = v.get("min-ngless-version") {
        check(mv, MIN_VERSION, "min-ngless-version.", &mut out);
    }
    if let Some(init) = v.get("init") {
        check(init, INIT, "init.", &mut out);
    }
    for f in items(v, "functions") {
        let fname = f
            .get("nglName")
            .and_then(|n| n.as_str())
            .unwrap_or("?")
            .to_string();
        let path = format!("functions[{fname}].");
        check(&f, FUNCTION, &path, &mut out);
        if let Some(a) = f.get("arg1") {
            check(a, ARG, &format!("{path}arg1."), &mut out);
        }
        for a in items(&f, "additional") {
            check(&a, ARG, &format!("{path}additional."), &mut out);
        }
        if let Some(r) = f.get("return") {
            check(r, RETURN, &format!("{path}return."), &mut out);
        }
    }
    for r in items(v, "references") {
        check(&r, REFERENCE, "references.", &mut out);
    }
    out
}

/// The module version names a directory (`Modules/<name>.ngm/<version>`), into which a known
/// module is also downloaded: it must be a single, plain path component, so that a script cannot
/// look for (or download) a module outside its module directory.
fn check_version_is_path_component(name: &str, version: &str) -> NgResult<()> {
    let valid = !version.is_empty()
        && version != "."
        && version != ".."
        && !version
            .chars()
            .any(|c| c == '/' || c == '\\' || c.is_control());
    if valid {
        Ok(())
    } else {
        Err(NgError::script(format!(
            "Invalid version {version:?} for module '{name}': a module version cannot be empty, \
             be '.' or '..', or contain '/', '\\' or control characters."
        )))
    }
}

/// Find and load an external module (mirrors `findLoad`). Searches the current directory, then the
/// global and user data directories, for `Modules/<name>.ngm/<version>/module.yaml`. If the module
/// is not found locally but is a [`known module`](KNOWN_MODULES), it is downloaded first.
pub fn find_load(name: &str, version: &str, data_dirs: &[String]) -> NgResult<ExternalModule> {
    check_version_is_path_component(name, version)?;
    let modpath = Path::new("Modules")
        .join(format!("{name}.ngm"))
        .join(version);
    let mut bases: Vec<PathBuf> = vec![PathBuf::from(".")];
    bases.extend(data_dirs.iter().map(PathBuf::from));
    let mut searched: Vec<PathBuf> = Vec::with_capacity(bases.len());
    for base in &bases {
        let dir = base.join(&modpath);
        let yaml = dir.join("module.yaml");
        crate::output::trace(
            0,
            &format!(
                "Looking for module '{name}' version {version} at {}",
                yaml.display()
            ),
        );
        searched.push(yaml.clone());
        if yaml.is_file() {
            return load_from_dir(name, version, dir);
        }
    }
    // Not found locally: a known module is downloaded into the user data directory and loaded from
    // there (mirrors `findLoad`'s `downloadModule` fallback).
    if is_known_module(name) {
        let dir = download_module(name, version)?;
        return load_from_dir(name, version, dir);
    }
    let locations = searched
        .iter()
        .map(|p| format!("\t{}", p.display()))
        .collect::<Vec<_>>()
        .join("\n");
    // The requested version was not found; check whether other versions of the same module
    // exist so we can point the user at them.
    let mut available: Vec<String> = Vec::new();
    let namedir = Path::new("Modules").join(format!("{name}.ngm"));
    for base in &bases {
        let dir = base.join(&namedir);
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            if entry.path().join("module.yaml").is_file() {
                if let Some(v) = entry.file_name().to_str() {
                    if !available.iter().any(|a| a == v) {
                        available.push(v.to_string());
                    }
                }
            }
        }
    }
    let available_msg = if available.is_empty() {
        String::new()
    } else {
        available.sort();
        format!(
            "\nOther versions of module '{name}' are available: {}.",
            available.join(", ")
        )
    };
    Err(NgError::new(
        NgErrorType::SystemError,
        format!(
            "Could not find external module '{name}' version {version}.\n\
             The following locations were searched:\n{locations}{available_msg}"
        ),
    ))
}

/// Check that the requested version matches the module file (mirrors `checkCompatible`: only the
/// major and minor components are compared).
fn check_compatible(name: &str, version: &str, module: &ExternalModule) -> NgResult<()> {
    let norm = |v: &str| -> Option<(String, String)> {
        let mut it = v.split('.');
        Some((it.next()?.to_string(), it.next()?.to_string()))
    };
    if norm(version) != norm(&module.version) {
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!(
                "Mismatched version information when loading module `{name}`.\n\t\
                 Expected {version} but file contains '{}'.",
                module.version
            ),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn module_version_must_be_a_plain_path_component() {
        // Found by fuzzing `ngless -n`: the version was joined into the module path (and the
        // download URL) as is, so `import "example-cmd" version "../../x"` reached outside the
        // module directory. Neither check may touch the network.
        for v in ["", ".", "..", "../../x", "a/b", "a\\b", "1.0\nx"] {
            let err = find_load("example-cmd", v, &[])
                .err()
                .expect("must be rejected");
            assert_eq!(err.kind, NgErrorType::ScriptError);
            assert!(
                err.message.contains("Invalid version"),
                "{v:?}: {}",
                err.message
            );
        }
        for v in ["1.0 beta", "1.0#x", "1.0?x", ".hidden", "[1]"] {
            let err = find_load("example-cmd", v, &[])
                .err()
                .expect("must be rejected");
            assert_eq!(err.kind, NgErrorType::ScriptError);
            assert!(
                err.message.contains("not a version that can be downloaded"),
                "{v:?}: {}",
                err.message
            );
        }
    }

    fn load(yaml: &str) -> NgResult<ExternalModule> {
        let raw: RawModule = serde_yaml::from_str(yaml).expect("valid YAML");
        ExternalModule::from_raw(raw, PathBuf::from("."))
    }

    #[test]
    fn parses_file_info_payload() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: readset, filetype: fq1, can_gzip: true}\n",
        )
        .unwrap();
        let ft = m.functions[0].arg1.file_info.as_ref().unwrap();
        assert_eq!(ft.base, FileTypeBase::FastqSingle);
        assert!(ft.can_gzip);
        assert!(!ft.can_bzip2);
    }

    #[test]
    fn no_file_info_without_filetype() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: readset}\n",
        )
        .unwrap();
        assert!(m.functions[0].arg1.file_info.is_none());
    }

    #[test]
    fn sequenceset_return_type() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: readset}\n    return: {rtype: sequenceset, name: contigs, extension: fna}\n",
        )
        .unwrap();
        assert_eq!(m.functions[0].ret.rtype, NGLType::SequenceSet);
    }

    #[test]
    fn check_syntax_rejects_illegal_filetype_combo() {
        // `counts` may only pair with `tsv`, not `sam`.
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: counts, filetype: sam}\n",
        )
        .unwrap();
        assert!(m.check_syntax().is_err());
    }

    #[test]
    fn check_syntax_rejects_named_arg1() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {name: input, atype: readset}\n",
        )
        .unwrap();
        assert!(m.check_syntax().is_err());
    }

    #[test]
    fn check_syntax_rejects_unnamed_additional() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: readset}\n    additional:\n      - {atype: flag}\n",
        )
        .unwrap();
        assert!(m.check_syntax().is_err());
    }

    #[test]
    fn parses_direct_reference_with_relative_paths() {
        let raw: RawModule = serde_yaml::from_str(
            "name: igc\nversion: '1.0'\nreferences:\n  - name: igc\n    fasta-file: igc.fna\n    \
             map-file: igc.functional.map\n",
        )
        .expect("valid YAML");
        let m = ExternalModule::from_raw(raw, PathBuf::from("/mods/igc.ngm/1.0")).unwrap();
        assert_eq!(m.references.len(), 1);
        match &m.references[0] {
            ExternalReference::Direct {
                name,
                fa_file,
                gtf_file,
                map_file,
                ..
            } => {
                assert_eq!(name, "igc");
                // Relative paths are resolved against the module directory.
                assert_eq!(fa_file, "/mods/igc.ngm/1.0/igc.fna");
                assert_eq!(
                    map_file.as_deref(),
                    Some("/mods/igc.ngm/1.0/igc.functional.map")
                );
                assert!(gtf_file.is_none());
            }
            other => panic!("expected a direct reference, got {other:?}"),
        }
    }

    #[test]
    fn parses_packaged_reference_and_keeps_urls() {
        let raw: RawModule = serde_yaml::from_str(
            "name: t\nversion: '0.0'\nreferences:\n  - rtype: packaged\n    name: catalog\n    \
             name-version: '1.2'\n    url: https://example.org/catalog.tar.gz\n    has-gtf: true\n  \
             - name: direct\n    fasta-file: https://example.org/d.fna.gz\n",
        )
        .expect("valid YAML");
        let m = ExternalModule::from_raw(raw, PathBuf::from("/mods/t.ngm/0.0")).unwrap();
        assert_eq!(m.references.len(), 2);
        match &m.references[0] {
            ExternalReference::Packaged {
                name, url, has_gtf, ..
            } => {
                assert_eq!(name, "catalog");
                assert_eq!(url, "https://example.org/catalog.tar.gz");
                assert!(has_gtf);
            }
            other => panic!("expected a packaged reference, got {other:?}"),
        }
        // A URL fasta-file is preserved verbatim (not joined onto the module directory).
        match &m.references[1] {
            ExternalReference::Direct { fa_file, .. } => {
                assert_eq!(fa_file, "https://example.org/d.fna.gz");
            }
            other => panic!("expected a direct reference, got {other:?}"),
        }
    }

    #[test]
    fn packaged_reference_names_must_be_path_components() {
        for (name, version) in [
            ("cat/alog", "1.0"),
            ("catalog", "../x"),
            ("catalog", ""),
            ("..", "1"),
        ] {
            let yaml = format!(
                "name: t\nversion: '0.0'\nreferences:\n  - rtype: packaged\n    name: '{name}'\n    \
                 name-version: '{version}'\n    url: https://example.org/c.tar.gz\n"
            );
            let raw: RawModule = serde_yaml::from_str(&yaml).expect("valid YAML");
            let err = ExternalModule::from_raw(raw, PathBuf::from("/mods/t.ngm/0.0"))
                .err()
                .unwrap_or_else(|| panic!("accepted name={name:?} version={version:?}"));
            assert!(format!("{err:?}").contains("invalid"), "{err:?}");
        }
    }

    #[test]
    fn check_syntax_accepts_legal_module() {
        let m = load(
            "name: t\nversion: '0.0'\nfunctions:\n  - nglName: f\n    arg0: ./x.sh\n    \
             arg1: {atype: mappedreadset, filetype: bam}\n    additional:\n      \
             - {name: verbose, atype: flag}\n",
        )
        .unwrap();
        assert!(m.check_syntax().is_ok());
    }
}
