//! Packaged reference-database resolution and auto-download, mirroring
//! `NGLess/ReferenceDatabases.hs` and the download helpers in `NGLess/Utils/Network.hs`.
//!
//! A packaged reference (e.g. `map(reads, reference="sacCer3")`) resolves to a directory laid out
//! as
//!
//! ```text
//! References/<name>/Sequence/BWAIndex/reference.fa.gz
//! References/<name>/Annotation/annotation.gtf.gz       (optional)
//! References/<name>/Annotation/functional.map.gz       (optional)
//! ```
//!
//! `ensure_data_present` first looks for an already-installed copy (user data dir, then global),
//! exactly as `findDataFiles` does. If none is found and the name is a builtin reference, it is
//! downloaded from the configured base URL and unpacked, mirroring `installData` →
//! `downloadExpandTar`.
//!
//! A *packaged* module reference (`rtype: 'packaged'` in a `module.yaml`) declares which annotation
//! files its pack contains (`has-gtf`, `has-mapfile`) and a `name-version`. Unlike the Haskell
//! build, which ignored all three, these determine the annotation that `count()` uses, the files an
//! install must contain, and the install directory (`References/<name>-<name-version>`), so that a
//! new version of a pack is downloaded instead of an older install being reused.

use std::fs;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::time::Duration;

use crate::errors::{NgError, NgErrorType, NgResult};
use crate::lockfile::{with_lock_file, with_lock_file_guard, LockParameters, WhenExistsStrategy};

/// A builtin reference: the canonical (short) name, an alias, and a pack version. Mirrors the
/// `builtinReferences` list in `ReferenceDatabases.hs`. These references were obtained from
/// Ensembl (see `build-scripts/create-standard-packs.py`).
struct BuiltinReference {
    /// Canonical name, e.g. `sacCer3`. Used to build the download URL.
    name: &'static str,
    /// Long alias, e.g. `Saccharomyces_cerevisiae_R64-1-1`.
    alias: &'static str,
}

const BUILTIN_REFERENCES: &[BuiltinReference] = &[
    bref("bosTau4", "Bos_taurus_UMD3.1"),
    bref("ce10", "Caenorhabditis_elegans_WBcel235"),
    bref("canFam3", "Canis_familiaris_CanFam3.1"),
    bref("dm5", "Drosophila_melanogaster_BDGP5"),
    bref("dm6", "Drosophila_melanogaster_BDGP6"),
    bref("gg4", "Gallus_gallus_Galgal4"),
    bref("gg5", "Gallus_gallus_5.0"),
    bref("hg19", "Homo_sapiens_GRCh37.p13"),
    bref("hg38.p7", "Homo_sapiens_GRCh38.p7"),
    bref("hg38.p10", "Homo_sapiens_GRCh38.p10"),
    bref("mm10.p2", "Mus_musculus_GRCm38.p2"),
    bref("mm10.p5", "Mus_musculus_GRCm38.p5"),
    bref("rn5", "Rattus_norvegicus_Rnor_5.0"),
    bref("rn6", "Rattus_norvegicus_Rnor_6.0"),
    bref("sacCer3", "Saccharomyces_cerevisiae_R64-1-1"),
    bref("susScr11", "Sus_scrofa.Sscrofa11.1"),
];

const fn bref(name: &'static str, alias: &'static str) -> BuiltinReference {
    BuiltinReference { name, alias }
}

/// The version directory that builtin references are downloaded from
/// (`<base>/References/<version>/<name>.tar.gz`).
///
/// In Haskell this followed the script's language version, so every language version needed its
/// own copy of the (unchanged) reference data on the server. It is now decoupled from the language
/// version: bump it only when the builtin reference data itself changes and has been uploaded.
pub const REFERENCE_DATA_VERSION: &str = "1.6";

/// The download base URL (mirrors `nConfDownloadBaseURL`). It comes from the configuration file's
/// `download-url` key (see `crate::configuration`); the `NGLESS_DOWNLOAD_BASE_URL` environment
/// variable overrides it when set (a Rust-only convenience the Haskell build lacks).
pub fn download_base_url() -> String {
    std::env::var("NGLESS_DOWNLOAD_BASE_URL")
        .unwrap_or_else(|_| crate::configuration::global().download_base_url.clone())
}

/// Is `name` a builtin reference (resolvable without importing a module)? Mirrors
/// `isBuiltinReference`.
pub fn is_builtin_reference(name: &str) -> bool {
    find_builtin(name).is_some()
}

/// All names by which a builtin reference can be requested: every canonical name plus every alias
/// (mirrors `(refName <$> builtinReferences) ++ mapMaybe refAlias builtinReferences` in
/// `ValidationIO.checkReferencesExist`). Used by the IO validation pass to recognise a valid
/// `map(..., reference=...)` argument before interpretation.
pub fn builtin_reference_names() -> Vec<String> {
    BUILTIN_REFERENCES
        .iter()
        .map(|r| r.name.to_string())
        .chain(BUILTIN_REFERENCES.iter().map(|r| r.alias.to_string()))
        .collect()
}

/// Find a builtin reference by name or alias (mirrors `findReference builtinReferences`).
fn find_builtin(name: &str) -> Option<&'static BuiltinReference> {
    BUILTIN_REFERENCES
        .iter()
        .find(|r| r.name == name || r.alias == name)
}

/// The relative path of the reference FASTA within a reference pack (mirrors `referencePath`).
const REFERENCE_PATH: &str = "Sequence/BWAIndex/reference.fa.gz";

/// The resolved on-disk paths of a reference pack (mirrors Haskell's `ReferenceFilePaths`).
///
/// For a builtin reference, `fa_file` and `gff_file` are always the canonical locations within the
/// pack — the GFF path is *constructed* unconditionally (not probed for existence), exactly as
/// `wrapRefDir` does — and `functional_map` is always `None`. A packaged module reference sets the
/// annotation files its `module.yaml` declares (`has-gtf`, `has-mapfile`), which are checked to
/// exist. A direct external-module reference (`module_direct_reference`) sets exactly the files
/// declared in its `references:` entry.
pub struct ReferenceFilePaths {
    pub fa_file: Option<String>,
    pub gff_file: Option<String>,
    pub functional_map: Option<String>,
}

/// Make sure the named reference is present, downloading it if necessary, and return the on-disk
/// paths of its FASTA and annotation files (mirrors `ensureDataPresent`).
///
/// The reference directory is named by the *user-typed* name, so `sacCer3` and its alias
/// `Saccharomyces_cerevisiae_R64-1-1` resolve to (and download into) separate directories — exactly
/// as in Haskell, where `installData`'s `destdir` uses the passed-in name while the URL uses the
/// canonical `refName`.
pub fn ensure_data_present(
    refname: &str,
    module_refs: &[crate::external_modules::ExternalReference],
) -> NgResult<ReferenceFilePaths> {
    // A direct module reference (`moduleDirectReference`) takes precedence over installed/builtin
    // packs, exactly as in Haskell's `ensureDataPresent`.
    if let Some(paths) = module_direct_reference(refname, module_refs)? {
        return Ok(paths);
    }
    let pack = packaged_module_reference(refname, module_refs);
    let dirname = pack.as_ref().map_or(refname, |p| p.dirname.as_str());
    let refdir = match find_data_files(dirname) {
        Some(refdir) => refdir,
        None => install_data(refname, module_refs)?,
    };
    let path_of = |rel: &str| refdir.join(rel).to_string_lossy().into_owned();
    match pack {
        None => Ok(ReferenceFilePaths {
            fa_file: Some(build_fa_path(&refdir)),
            gff_file: Some(path_of(GFF_PATH)),
            functional_map: None,
        }),
        Some(pack) => {
            // The install may predate this version of NGLess (which did not check the declared
            // annotation files) or have been modified since.
            if let Some(missing) = missing_files(&refdir, &pack.required_files()) {
                return Err(NgError::new(
                    NgErrorType::DataError,
                    format!(
                        "Reference '{refname}' is installed in '{}', but it does not contain {missing} \
                         (which its module declares). Remove that directory to download it again.",
                        refdir.display()
                    ),
                ));
            }
            Ok(ReferenceFilePaths {
                fa_file: Some(build_fa_path(&refdir)),
                gff_file: pack.has_gtf.then(|| path_of(GFF_PATH)),
                functional_map: pack.has_mapfile.then(|| path_of(FUNCTIONAL_MAP_PATH)),
            })
        }
    }
}

/// A packaged module reference, as declared in its `module.yaml`.
struct PackagedReference {
    url: String,
    /// The directory it is installed in, under `References/`: `<name>-<name-version>`, so that
    /// each version of a pack is installed (and found) separately.
    dirname: String,
    has_gtf: bool,
    has_mapfile: bool,
}

impl PackagedReference {
    /// The files the pack must contain: the FASTA and every declared annotation file.
    fn required_files(&self) -> Vec<&'static str> {
        let mut files = vec![REFERENCE_PATH];
        if self.has_gtf {
            files.push(GFF_PATH);
        }
        if self.has_mapfile {
            files.push(FUNCTIONAL_MAP_PATH);
        }
        files
    }
}

/// The packaged module reference named `refname`, if any. Packaged references are searched before
/// the builtin ones (mirrors `installData`'s `findReference (refs ++ builtinReferences)`).
fn packaged_module_reference(
    refname: &str,
    module_refs: &[crate::external_modules::ExternalReference],
) -> Option<PackagedReference> {
    use crate::external_modules::ExternalReference;
    module_refs.iter().find_map(|r| match r {
        ExternalReference::Packaged {
            name,
            name_version,
            url,
            has_gtf,
            has_mapfile,
        } if name == refname => Some(PackagedReference {
            url: url.clone(),
            dirname: format!("{name}-{name_version}"),
            has_gtf: *has_gtf,
            has_mapfile: *has_mapfile,
        }),
        _ => None,
    })
}

/// The `files` (relative paths) missing from `dir`, quoted and comma-separated, or `None` if they
/// are all present.
fn missing_files(dir: &Path, files: &[&str]) -> Option<String> {
    let missing: Vec<String> = files
        .iter()
        .filter(|f| !dir.join(f).is_file())
        .map(|f| format!("'{f}'"))
        .collect();
    (!missing.is_empty()).then(|| missing.join(", "))
}

/// Resolve a direct external-module reference (mirrors `moduleDirectReference`): find the first
/// loaded module `references:` entry whose name matches `refname`, downloading any URL-valued files
/// into the module's `cached/` directory. Returns `None` if no direct reference matches.
fn module_direct_reference(
    refname: &str,
    module_refs: &[crate::external_modules::ExternalReference],
) -> NgResult<Option<ReferenceFilePaths>> {
    use crate::external_modules::ExternalReference;
    for r in module_refs {
        if let ExternalReference::Direct {
            name,
            module_dir,
            fa_file,
            gtf_file,
            map_file,
        } = r
        {
            if name == refname {
                let fa = download_if_url(module_dir, &format!("{refname}.fna.gz"), Some(fa_file))?;
                let gtf = download_if_url(
                    module_dir,
                    &format!("{refname}.gff.gz"),
                    gtf_file.as_deref(),
                )?;
                let map = download_if_url(
                    module_dir,
                    &format!("{refname}.tsv.gz"),
                    map_file.as_deref(),
                )?;
                return Ok(Some(ReferenceFilePaths {
                    fa_file: fa,
                    gff_file: gtf,
                    functional_map: map,
                }));
            }
        }
    }
    Ok(None)
}

/// If `path` is a URL, download it into `<basedir>/cached/<fname>` (once, guarded by a lock) and
/// return the local path; a non-URL path is returned unchanged (mirrors `downloadIfUrl`).
fn download_if_url(basedir: &Path, fname: &str, path: Option<&str>) -> NgResult<Option<String>> {
    let path = match path {
        None => return Ok(None),
        Some(p) => p,
    };
    if !is_url(path) {
        return Ok(Some(path.to_string()));
    }
    let cached_dir = basedir.join("cached");
    fs::create_dir_all(&cached_dir).ok();
    let local = cached_dir.join(fname);
    if !local.is_file() {
        let params = download_lock_parameters(&local);
        let local_c = local.clone();
        let url = path.to_string();
        with_lock_file(params, || {
            if !local_c.is_file() {
                download_file(&url, &local_c)?;
            }
            Ok(())
        })?;
    }
    Ok(Some(local.to_string_lossy().into_owned()))
}

fn build_fa_path(refdir: &Path) -> String {
    refdir.join(REFERENCE_PATH).to_string_lossy().into_owned()
}

/// Look for an already-installed reference, user data directory first then global (mirrors
/// `findDataFiles`'s `User <|> Root`). A directory counts as present only when the FASTA exists.
fn find_data_files(refname: &str) -> Option<PathBuf> {
    for base in data_directories() {
        let refdir = Path::new(&base).join("References").join(refname);
        if refdir.join(REFERENCE_PATH).is_file() {
            return Some(refdir);
        }
    }
    None
}

/// Download and install a reference, returning its directory (mirrors `installData`).
///
/// Public so the `--install-reference-data` sub-mode (`InstallReferenceMode` in `Execs/Main.hs`)
/// can drive it directly, in addition to the on-demand `map(..., reference=...)` path.
pub fn install_data(
    refname: &str,
    module_refs: &[crate::external_modules::ExternalReference],
) -> NgResult<PathBuf> {
    // A packaged module reference is searched before the builtin list (mirrors `installData`'s
    // `findReference (refs ++ builtinReferences)`, where `refs` are the modules' packaged references);
    // its URL is used directly. It is installed in a directory named by its version and must contain
    // the annotation files it declares.
    let (url, dirname, required) = match packaged_module_reference(refname, module_refs) {
        Some(pack) => {
            let required = pack.required_files();
            (pack.url, pack.dirname, required)
        }
        None => {
            let bref = find_builtin(refname).ok_or_else(|| {
                // Suggest the closest builtin reference name or alias ("Did you mean ...?").
                let mut allnames: Vec<&str> = Vec::new();
                for r in BUILTIN_REFERENCES {
                    allnames.push(r.name);
                    allnames.push(r.alias);
                }
                let sug = crate::suggestion::suggestion_message(refname, &allnames);
                let sep = if sug.is_empty() { "" } else { " " };
                NgError::script(format!(
                    "Could not find reference '{refname}'. It is not builtin nor in one of the \
                     loaded modules.{sep}{sug}"
                ))
            })?;

            let base = download_base_url();
            let base = base.trim_end_matches('/');
            // The URL uses the canonical reference name; the install directory uses the user-typed
            // name.
            (
                format!(
                    "{base}/References/{REFERENCE_DATA_VERSION}/{}.tar.gz",
                    bref.name
                ),
                refname.to_string(),
                vec![REFERENCE_PATH],
            )
        }
    };

    let basedir = install_basedir()?;
    let destdir = basedir.join("References").join(&dirname);

    // Guard the download+unpack with a lock so two concurrent NGLess processes installing the same
    // reference do not race on `destdir`. This goes beyond the Haskell builtin `installData` path
    // (which is unlocked — only URL-typed module references lock, via `downloadIfUrl`), closing a
    // known concurrency gap noted in the migration plan. The lock parameters mirror
    // `downloadIfUrl`'s. We recheck `find_data_files` under the lock: another process may have
    // finished the install while we waited.
    //
    // The install itself is transactional: the archive is downloaded and unpacked into a private
    // staging directory next to `destdir`, checked for the reference FASTA, and only then renamed
    // into place. A failed or interrupted install therefore never leaves a partial `destdir` that a
    // later run would mistake for a complete reference (`find_data_files` only checks the FASTA).
    let parent = destdir.parent().unwrap_or(&basedir).to_path_buf();
    with_lock_file_guard(download_lock_parameters(&destdir), |lock| {
        if find_data_files(&dirname).is_some() {
            return Ok(());
        }
        crate::output::info(0, &format!("Starting download from {url}"));
        let staging = download_to_staging(&url, &parent)?;
        if let Some(missing) = missing_files(staging.path(), &required) {
            return Err(NgError::new(
                NgErrorType::DataError,
                format!(
                    "Reference archive downloaded from {url} does not contain the expected \
                     file(s) {missing}."
                ),
            ));
        }
        lock.verify()?;
        publish_dir(staging.path(), &destdir)?;
        crate::output::info(0, "Reference download completed!");
        Ok(())
    })?;
    Ok(destdir)
}

/// Lock parameters guarding the installation of `target` (a reference or module directory, or a
/// cached file): the lock file is `<target>.download.lock`, so concurrent installs of the same
/// package serialise while installs of different packages proceed independently. The parent
/// directory is created so the lock file can be.
///
/// A lock not refreshed for five minutes is taken to belong to a dead process. The holder's
/// heartbeat refreshes it every [`crate::lockfile::heartbeat_interval`] of that (75 seconds), so a
/// healthy download of any length keeps it, and callers [`verify`](crate::lockfile::LockGuard::verify)
/// the lock again right before publishing.
pub(crate) fn download_lock_parameters(target: &Path) -> LockParameters {
    let lock_fname = {
        let mut p = target.as_os_str().to_os_string();
        p.push(".download.lock");
        PathBuf::from(p)
    };
    if let Some(parent) = lock_fname.parent() {
        let _ = fs::create_dir_all(parent);
    }
    LockParameters {
        lock_fname,
        max_age: Duration::from_secs(300),
        when_exists: WhenExistsStrategy::IfLockedRetry {
            nr_retries: 37 * 60,
            time_between: Duration::from_secs(60),
        },
        mtime_update: true,
    }
}

/// A path next to `base` that no other process or thread will choose: `base` with
/// `.ngless-<tag>-<pid>-<nanos>-<counter>` appended. Used for temporary download files and
/// staging directories, which must live on the same filesystem as their final location so that
/// publishing them is a single `rename`.
fn unique_sibling(base: &Path, tag: &str) -> PathBuf {
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    let n = COUNTER.fetch_add(1, Ordering::Relaxed);
    let mut p = base.as_os_str().to_os_string();
    p.push(format!(".ngless-{tag}-{}-{nanos}-{n}", std::process::id()));
    PathBuf::from(p)
}

/// A private directory into which a downloaded archive is unpacked before it is published. It is
/// removed (with whatever is left in it) when dropped, so a failed install cleans up after itself.
pub(crate) struct StagingDir {
    path: PathBuf,
}

impl StagingDir {
    pub(crate) fn path(&self) -> &Path {
        &self.path
    }
}

impl Drop for StagingDir {
    fn drop(&mut self) {
        // After a successful `publish_dir(self.path(), ..)` the directory no longer exists; the
        // error is ignored.
        let _ = fs::remove_dir_all(&self.path);
    }
}

/// Download the `.tar.gz` at `url` and unpack it into a fresh, exclusively created staging
/// directory inside `parent` (which is created if needed). The archive itself goes to an exclusive
/// temporary file that is removed afterwards. Nothing outside the staging directory is touched, so
/// concurrent downloads (even of different packages into the same `parent`) cannot interfere.
///
/// Archives are trusted content (references and external modules, which may run commands, come
/// from the configured download server). The `tar` crate refuses entries with absolute paths or
/// `..` components, so extraction stays inside the staging directory.
pub(crate) fn download_to_staging(url: &str, parent: &Path) -> NgResult<StagingDir> {
    fs::create_dir_all(parent).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not create directory {}: {e}", parent.display()),
        )
    })?;
    let staging_path = unique_sibling(&parent.join("download"), "staging");
    fs::create_dir(&staging_path).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!(
                "Could not create staging directory {}: {e}",
                staging_path.display()
            ),
        )
    })?;
    let staging = StagingDir { path: staging_path };
    unpack_tar_from_url(url, staging.path(), staging.path())?;
    Ok(staging)
}

/// Download the `.tar.gz` at `url` to an exclusive temporary file next to `tar_base` and unpack it
/// into `destdir`, removing the archive afterwards (whether or not unpacking succeeded).
fn unpack_tar_from_url(url: &str, tar_base: &Path, destdir: &Path) -> NgResult<()> {
    let tar_name = unique_sibling(tar_base, "archive");
    let result = (|| {
        download_file(url, &tar_name)?;
        let f = fs::File::open(&tar_name).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not open downloaded file {}: {e}", tar_name.display()),
            )
        })?;
        let gz = flate2::read::GzDecoder::new(f);
        let mut archive = tar::Archive::new(gz);
        archive.unpack(destdir).map_err(|e| {
            NgError::new(
                NgErrorType::DataError,
                format!(
                    "Could not unpack archive downloaded from {url} into {}: {e}",
                    destdir.display()
                ),
            )
        })
    })();
    let _ = fs::remove_file(&tar_name);
    result
}

/// Atomically publish the fully prepared directory `src` as `dest` (same filesystem) with a single
/// `rename`. Callers hold the package's download lock (and have just
/// [`verify`](crate::lockfile::LockGuard::verify)-ed it) and have already established that `dest` is
/// not a complete install, so an existing `dest` is a leftover partial install (e.g. from an older
/// NGLess that unpacked in place): it is moved aside and deleted. Readers see either no `dest` or
/// the complete one.
pub(crate) fn publish_dir(src: &Path, dest: &Path) -> NgResult<()> {
    if let Some(parent) = dest.parent() {
        let _ = fs::create_dir_all(parent);
    }
    let old = if fs::symlink_metadata(dest).is_ok() {
        let aside = unique_sibling(dest, "old");
        fs::rename(dest, &aside).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!(
                    "Could not move incomplete install {} out of the way: {e}",
                    dest.display()
                ),
            )
        })?;
        Some(aside)
    } else {
        None
    };
    if let Err(e) = fs::rename(src, dest) {
        if let Some(aside) = &old {
            let _ = fs::rename(aside, dest);
        }
        return Err(NgError::new(
            NgErrorType::SystemError,
            format!(
                "Could not install {} into {}: {e}",
                src.display(),
                dest.display()
            ),
        ));
    }
    if let Some(aside) = old {
        let _ = fs::remove_dir_all(&aside).or_else(|_| fs::remove_file(&aside));
    }
    Ok(())
}

/// Choose where to install a reference: the global data directory if it is creatable and writable,
/// otherwise the user data directory (mirrors `installData Nothing`'s `canInstallGlobal` check).
fn install_basedir() -> NgResult<PathBuf> {
    if let Some(global) = global_data_directory() {
        if fs::create_dir_all(&global).is_ok() && is_writable(&global) {
            return Ok(global);
        }
    }
    user_data_directory().ok_or_else(|| {
        NgError::new(
            NgErrorType::SystemError,
            "Could not determine a data directory to install the reference into ($HOME is unset).",
        )
    })
}

/// Probe whether `dir` is writable by attempting to create (and immediately remove) a marker file.
fn is_writable(dir: &Path) -> bool {
    let probe = dir.join(".ngless-write-probe");
    match fs::File::create(&probe) {
        Ok(_) => {
            let _ = fs::remove_file(&probe);
            true
        }
        Err(_) => false,
    }
}

/// Download a `.tar.gz` from `url` and expand it directly into `destdir` (mirrors
/// `downloadExpandTar`). The archive is downloaded to an exclusive temporary file next to `destdir`
/// and removed afterwards.
///
/// This unpacks *in place* and is therefore not transactional: it is only used by the interactive
/// `--download-demo` sub-mode to expand a demo into the current directory. References and external
/// modules are installed through [`download_to_staging`] + [`publish_dir`] instead.
pub fn download_expand_tar(url: &str, destdir: &Path) -> NgResult<()> {
    fs::create_dir_all(destdir).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not create directory {}: {e}", destdir.display()),
        )
    })?;
    unpack_tar_from_url(url, &destdir.join("download"), destdir)
}

/// Download `url` to `dest` over HTTP(S) (mirrors `downloadFile`). Sends the same `User-Agent`
/// header as the Haskell build (`NGLess/<version>`).
///
/// Public so the `--download-file` sub-mode (`DownloadFileMode` in `Execs/Main.hs`) can download a
/// single file to a user-named local path.
pub fn download_file(url: &str, dest: &Path) -> NgResult<()> {
    let user_agent = format!("NGLess/{}", crate::version::VERSION_STR);
    let resp = ureq::get(url)
        .set("User-Agent", &user_agent)
        .call()
        .map_err(|e| match e {
            ureq::Error::Status(code, _) => NgError::new(
                NgErrorType::SystemError,
                format!("Could not connect to {url} (got error code: {code})"),
            ),
            other => NgError::new(
                NgErrorType::SystemError,
                format!("Could not download {url}: {other}"),
            ),
        })?;

    // When the server reports the body size we render a progress bar while streaming (mirrors the
    // `Content-Length` branch of `downloadFile`/`printProgress`); otherwise we stream without one.
    let content_length = resp
        .header("Content-Length")
        .and_then(|s| s.trim().parse::<u64>().ok());

    // Stream the body to `dest`, writing to a temporary sibling first so a partial download never
    // leaves a corrupt file in place (mirrors `sinkFileCautious`). The temporary name is unique and
    // created exclusively, so concurrent downloads to the same `dest` cannot write into each other's
    // file; the final `rename` is atomic.
    let tmp = unique_sibling(dest, "download-tmp");
    let mut out = fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&tmp)
        .map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not create {}: {e}", tmp.display()),
            )
        })?;
    let mut reader = resp.into_reader();
    let stream_result = match content_length {
        Some(total) if total > 0 => stream_with_progress(url, &mut reader, &mut out, total),
        _ => std::io::copy(&mut reader, &mut out).map(|_| ()),
    };
    stream_result.map_err(|e| {
        let _ = fs::remove_file(&tmp);
        NgError::new(
            NgErrorType::SystemError,
            format!("Error while downloading {url}: {e}"),
        )
    })?;
    out.flush().ok();
    drop(out);
    fs::rename(&tmp, dest).map_err(|e| {
        let _ = fs::remove_file(&tmp);
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not finalise download into {}: {e}", dest.display()),
        )
    })?;
    Ok(())
}

/// Copy `reader` into `out`, updating a terminal progress bar as bytes flow (mirrors
/// `printProgress`). `total` is the expected body size from `Content-Length`; the bar shows
/// `bytes-so-far / total`. The bar draws only on a terminal and throttles itself (see
/// [`crate::progress`]), so this stays cheap and silent when output is redirected.
fn stream_with_progress<R: Read, W: Write>(
    url: &str,
    reader: &mut R,
    out: &mut W,
    total: u64,
) -> std::io::Result<()> {
    let mut pbar = crate::progress::ProgressBar::new(format!("Downloading {url}"), 40);
    let mut buf = [0u8; 64 * 1024];
    let mut done: u64 = 0;
    loop {
        let n = reader.read(&mut buf)?;
        if n == 0 {
            break;
        }
        out.write_all(&buf[..n])?;
        done += n as u64;
        pbar.update(done as f64 / total as f64);
    }
    Ok(())
}

/// Is `p` a remote URL (mirrors `isUrl`)? Used by `download_or_copy_file` to decide between an
/// HTTP download and a local file copy.
pub fn is_url(p: &str) -> bool {
    p.starts_with("http://") || p.starts_with("https://") || p.starts_with("ftp://")
}

/// Download `src` (if it is a URL) or copy it from the local filesystem, into `dest` (mirrors
/// `downloadOrCopyFile`).
pub fn download_or_copy_file(src: &str, dest: &Path) -> NgResult<()> {
    if is_url(src) {
        download_file(src, dest)
    } else {
        fs::copy(src, dest).map(|_| ()).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not copy {src} to {}: {e}", dest.display()),
            )
        })
    }
}

/// Relative paths within a reference pack (mirror `referencePath`/`gffPath`/`functionalMapPath`).
const GFF_PATH: &str = "Annotation/annotation.gtf.gz";
const FUNCTIONAL_MAP_PATH: &str = "Annotation/functional.map.gz";

/// Build a reference package (`--create-reference-pack`), mirroring `createReferencePack`. Downloads
/// (or copies) the genome FASTA and optional GTF/functional-map into a temporary reference layout,
/// builds the bwa index, then writes a gzipped tar of the lot to `oname`.
pub fn create_reference_pack(
    oname: &str,
    reference: &str,
    mgtf: Option<&str>,
    mfunc: Option<&str>,
) -> NgResult<()> {
    crate::output::info(0, "Starting packaging (will download and index genomes)...");

    // A throwaway working directory under the configured temporary directory (mirrors
    // `createTempDir "ngless_ref_creator_"`). Cleaned up at the end of the function.
    let tmpdir = make_temp_dir("ngless_ref_creator_")?;
    crate::output::debug(
        0,
        &format!("Working with temporary directory: {}", tmpdir.display()),
    );

    let result = (|| {
        fs::create_dir_all(tmpdir.join("Sequence/BWAIndex"))
            .and_then(|_| fs::create_dir_all(tmpdir.join("Annotation")))
            .map_err(|e| {
                NgError::new(
                    NgErrorType::SystemError,
                    format!(
                        "Could not create reference layout in {}: {e}",
                        tmpdir.display()
                    ),
                )
            })?;

        let fa_path = tmpdir.join(REFERENCE_PATH);
        download_or_copy_file(reference, &fa_path)?;
        if let Some(gtf) = mgtf {
            download_or_copy_file(gtf, &tmpdir.join(GFF_PATH))?;
        }
        if let Some(func) = mfunc {
            download_or_copy_file(func, &tmpdir.join(FUNCTIONAL_MAP_PATH))?;
        }

        let fa_path_str = fa_path.to_string_lossy().into_owned();
        crate::mapper::create_index(&fa_path_str)?;

        // The archive layout is the reference pack's relative paths: the FASTA, the five bwa index
        // files (named `<base>-bwa-<ver>.gz.<ext>`, mirroring `indexFiles`), then the optional
        // annotation/functional-map files.
        let index_prefix = crate::mapper::index_prefix(&fa_path_str)?;
        let mut entries: Vec<(PathBuf, String)> =
            vec![(fa_path.clone(), REFERENCE_PATH.to_string())];
        for ext in [".amb", ".ann", ".bwt", ".pac", ".sa"] {
            let disk = PathBuf::from(format!("{index_prefix}{ext}"));
            // Archive name is the path relative to tmpdir.
            let rel = disk
                .strip_prefix(&tmpdir)
                .map(|p| p.to_string_lossy().into_owned())
                .unwrap_or_else(|_| disk.to_string_lossy().into_owned());
            entries.push((disk, rel));
        }
        if mgtf.is_some() {
            entries.push((tmpdir.join(GFF_PATH), GFF_PATH.to_string()));
        }
        if mfunc.is_some() {
            entries.push((
                tmpdir.join(FUNCTIONAL_MAP_PATH),
                FUNCTIONAL_MAP_PATH.to_string(),
            ));
        }

        write_targz(oname, &entries)?;
        crate::output::message(
            crate::output::OutputType::Result,
            0,
            &format!("Created reference package in file {oname}"),
        );
        Ok(())
    })();

    // Best-effort cleanup of the working directory (mirrors `release rk`).
    let _ = fs::remove_dir_all(&tmpdir);
    result
}

/// Create a uniquely named temporary directory under the configured temporary directory.
fn make_temp_dir(prefix: &str) -> NgResult<PathBuf> {
    let base = {
        let dir = &crate::configuration::global().temporary_directory;
        if dir.is_empty() {
            std::env::temp_dir()
        } else {
            PathBuf::from(dir)
        }
    };
    fs::create_dir_all(&base).ok();
    // A monotonic-enough suffix from the current time + process id avoids collisions without an
    // extra dependency.
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    let candidate = base.join(format!("{prefix}{}_{nanos}", std::process::id()));
    fs::create_dir(&candidate).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!(
                "Could not create temporary directory {}: {e}",
                candidate.display()
            ),
        )
    })?;
    Ok(candidate)
}

/// Write a gzip-compressed tar archive to `oname`, adding each `(disk_path, archive_name)` entry
/// (mirrors `GZip.compress . Tar.write =<< Tar.pack tmpdir filelist`).
fn write_targz(oname: &str, entries: &[(PathBuf, String)]) -> NgResult<()> {
    let out = fs::File::create(oname).map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not create reference package {oname}: {e}"),
        )
    })?;
    let gz = flate2::write::GzEncoder::new(out, flate2::Compression::default());
    let mut builder = tar::Builder::new(gz);
    for (disk, name) in entries {
        builder.append_path_with_name(disk, name).map_err(|e| {
            NgError::new(
                NgErrorType::SystemError,
                format!("Could not add {} to {oname}: {e}", disk.display()),
            )
        })?;
    }
    let gz = builder.into_inner().map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not finalise reference package {oname}: {e}"),
        )
    })?;
    gz.finish().map_err(|e| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not finalise reference package {oname}: {e}"),
        )
    })?;
    Ok(())
}

/// The user data directory (mirrors `nConfUserDataDirectory`): defaults to
/// `$XDG_DATA_HOME/ngless/data` or `$HOME/.local/share/ngless/data`, overridable via the
/// `user-data-directory` config key.
pub fn user_data_directory() -> Option<PathBuf> {
    let dir = &crate::configuration::global().user_data_directory;
    if dir.is_empty() {
        None
    } else {
        Some(PathBuf::from(dir))
    }
}

/// The global data directory (mirrors `nConfGlobalDataDirectory`): defaults to
/// `<binary-dir>/../share/ngless/data`, overridable via the `global-data-directory` config key.
fn global_data_directory() -> Option<PathBuf> {
    let dir = &crate::configuration::global().global_data_directory;
    if dir.is_empty() {
        None
    } else {
        Some(PathBuf::from(dir))
    }
}

/// The NGLess data directories, in search order (user then global), mirroring `findDataFiles`'s
/// `User <|> Root`.
pub fn data_directories() -> Vec<String> {
    let mut dirs = Vec::new();
    if let Some(user) = user_data_directory() {
        dirs.push(user.to_string_lossy().into_owned());
    }
    if let Some(global) = global_data_directory() {
        dirs.push(global.to_string_lossy().into_owned());
    }
    dirs
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::BufRead;

    /// Serve `body` with the given HTTP status to each of `n` connections on a local port; returns
    /// the base URL.
    fn serve(status: u16, body: Vec<u8>, n: usize) -> String {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        std::thread::spawn(move || {
            for stream in listener.incoming().take(n) {
                let mut stream = stream.unwrap();
                let mut reader = std::io::BufReader::new(stream.try_clone().unwrap());
                let mut line = String::new();
                while reader.read_line(&mut line).unwrap() > 0 {
                    if line == "\r\n" {
                        break;
                    }
                    line.clear();
                }
                let head = format!(
                    "HTTP/1.1 {status} X\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                    body.len()
                );
                stream.write_all(head.as_bytes()).unwrap();
                stream.write_all(&body).unwrap();
            }
        });
        format!("http://{addr}")
    }

    fn targz(entries: &[(&str, &[u8])]) -> Vec<u8> {
        let gz = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::default());
        let mut builder = tar::Builder::new(gz);
        for (name, data) in entries {
            let mut header = tar::Header::new_gnu();
            header.set_size(data.len() as u64);
            header.set_mode(0o644);
            header.set_cksum();
            builder.append_data(&mut header, name, *data).unwrap();
        }
        builder.into_inner().unwrap().finish().unwrap()
    }

    fn scratch(tag: &str) -> PathBuf {
        let d = unique_sibling(&std::env::temp_dir().join("ngless-reference-test"), tag);
        fs::create_dir_all(&d).unwrap();
        d
    }

    fn names(dir: &Path) -> Vec<String> {
        let mut v: Vec<String> = fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        v.sort();
        v
    }

    fn packaged(has_gtf: bool, has_mapfile: bool) -> crate::external_modules::ExternalReference {
        crate::external_modules::ExternalReference::Packaged {
            name: "catalog".into(),
            name_version: "1.2".into(),
            url: "https://example.org/catalog.tar.gz".into(),
            has_gtf,
            has_mapfile,
        }
    }

    #[test]
    fn packaged_reference_layout_follows_manifest() {
        let refs = [packaged(false, true)];
        assert!(packaged_module_reference("other", &refs).is_none());
        let pack = packaged_module_reference("catalog", &refs).unwrap();
        // The version is part of the install directory.
        assert_eq!(pack.dirname, "catalog-1.2");
        assert_eq!(
            pack.required_files(),
            vec![REFERENCE_PATH, FUNCTIONAL_MAP_PATH]
        );
        let pack = packaged_module_reference("catalog", &[packaged(true, false)]).unwrap();
        assert_eq!(pack.required_files(), vec![REFERENCE_PATH, GFF_PATH]);
        let pack = packaged_module_reference("catalog", &[packaged(false, false)]).unwrap();
        assert_eq!(pack.required_files(), vec![REFERENCE_PATH]);
    }

    #[test]
    fn missing_files_lists_absent_declared_files() {
        let dir = scratch("missing");
        fs::create_dir_all(dir.join("Sequence/BWAIndex")).unwrap();
        fs::write(dir.join(REFERENCE_PATH), b"").unwrap();
        assert_eq!(missing_files(&dir, &[REFERENCE_PATH]), None);
        assert_eq!(
            missing_files(&dir, &[REFERENCE_PATH, GFF_PATH, FUNCTIONAL_MAP_PATH]),
            Some(format!("'{GFF_PATH}', '{FUNCTIONAL_MAP_PATH}'"))
        );
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn unique_siblings_differ() {
        let base = Path::new("/x/y");
        assert_ne!(unique_sibling(base, "t"), unique_sibling(base, "t"));
        assert_eq!(unique_sibling(base, "t").parent(), Some(Path::new("/x")));
    }

    #[test]
    fn staged_install_publishes_complete_tree_only() {
        let parent = scratch("staged");
        let url = serve(200, targz(&[(REFERENCE_PATH, b">a\nACGT\n")]), 1);
        let dest = parent.join("ref");
        // A leftover partial install (no FASTA) is replaced.
        fs::create_dir_all(dest.join("Annotation")).unwrap();
        let staging = download_to_staging(&format!("{url}/r.tar.gz"), &parent).unwrap();
        assert!(staging.path().join(REFERENCE_PATH).is_file());
        publish_dir(staging.path(), &dest).unwrap();
        drop(staging);
        assert!(dest.join(REFERENCE_PATH).is_file());
        assert!(!dest.join("Annotation").exists());
        // No archive, temporary, staging or set-aside paths are left behind.
        assert_eq!(names(&parent), vec!["ref".to_string()]);
        fs::remove_dir_all(&parent).unwrap();
    }

    #[test]
    fn failed_download_leaves_nothing_behind() {
        let parent = scratch("failed");
        let url = serve(404, b"not found".to_vec(), 1);
        assert!(download_to_staging(&format!("{url}/r.tar.gz"), &parent).is_err());
        assert!(names(&parent).is_empty());

        // A corrupt archive is likewise cleaned up.
        let url = serve(200, b"this is not a gzip file".to_vec(), 1);
        assert!(download_to_staging(&format!("{url}/r.tar.gz"), &parent).is_err());
        assert!(names(&parent).is_empty());
        fs::remove_dir_all(&parent).unwrap();
    }

    #[test]
    fn concurrent_downloads_do_not_share_paths() {
        let parent = scratch("concurrent");
        let a = serve(200, targz(&[("Modules/a.ngm/1.0/module.yaml", b"a")]), 1);
        let b = serve(200, targz(&[("Modules/b.ngm/1.0/module.yaml", b"b")]), 1);
        let (pa, pb) = (parent.clone(), parent.clone());
        let ta = std::thread::spawn(move || download_to_staging(&format!("{a}/a"), &pa).unwrap());
        let tb = std::thread::spawn(move || download_to_staging(&format!("{b}/b"), &pb).unwrap());
        let (sa, sb) = (ta.join().unwrap(), tb.join().unwrap());
        assert_ne!(sa.path(), sb.path());
        assert!(sa.path().join("Modules/a.ngm/1.0/module.yaml").is_file());
        assert!(!sa.path().join("Modules/b.ngm").exists());
        assert!(sb.path().join("Modules/b.ngm/1.0/module.yaml").is_file());
        drop((sa, sb));
        assert!(names(&parent).is_empty());
        fs::remove_dir_all(&parent).unwrap();
    }
}
