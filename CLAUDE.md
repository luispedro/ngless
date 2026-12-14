# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

NGLess is a domain-specific language for NGS (next-generation sequencing) data processing,
aimed at metagenomics pipelines (FASTQ preprocessing → mapping → feature counting). The
`.ngl` script language is versioned; scripts declare a version on their first line. This build
supports exactly **one** language version, `ngless "1.7"` — declaring any other version
(including the older `"1.6"`) is a hard error (see `LANGUAGE_VERSION` in `cli.rs`).

**Implementation status (important):** NGLess was rewritten from Haskell to Rust. As of the
1.6 release the Haskell implementation was *completely removed* and the Rust code at the repo
root (`Cargo.toml`, `src/`) is the sole, supported implementation. Many doc comments in `src/`
are **stale** — they still describe features as "deferred to a later milestone" or "a scaffold"
even where the Rust code fully implements them. Do not trust those; treat the Rust code as the
full implementation. `rust-migration.md` is the most
accurate status doc (all 111 functional tests pass against the Rust binary). Current crate
version is `1.7.0` (see `Cargo.toml`), **not yet released** (`DATE_STR` is `"unreleased"`); the
latest release is 1.6.2, released 8 December 2026. Language version 1.7 replaced 1.6: built-in
modules are imported at `version "1.7"`, and `"1.6"` imports still load with a deprecation warning
(`PREVIOUS_MODULE_VERSIONS` in `modules.rs`).

## Build & test

```sh
cargo build --release          # produces target/release/ngless
cargo test                     # unit tests (in-module #[cfg(test)])
cargo test <name>              # run a single unit test by name
cargo fmt --all -- --check     # formatting is enforced in CI
```

Functional test suite (the primary correctness bar):

```sh
NGLESS_BIN=target/release/ngless ./run-tests.sh          # all tests
NGLESS_BIN=target/release/ngless ./run-tests.sh regression   # only tests/regression*
```

`run-tests.sh` iterates `tests/*/`. Each test dir contains one or more `*.ngl` scripts and
committed `expected.*` files; the harness runs ngless and `diff`s actual output against
`expected.*`. A dir may also have `cmdargs` (extra CLI args), `run.sh` (custom invocation),
`check.sh` (extra assertions), and `cleanup.sh`. Dirs named `error-*` expect a non-zero exit;
`error-validation-*` run with `-n` (validate only). Most `expected.*` files were originally
produced by the old Haskell binary; the suite is the regression gate for output, but exact
Haskell parity is **no longer a goal** (see "Output stability" below).

Always set `NGLESS_BIN`: without it, the harness tests whatever `ngless` is on `$PATH`
(e.g. a bioconda install), not your build. Each test runs as
`$NGLESS_BIN --quiet -t temp [cmdargs] *.ngl`, inside the test dir. The harness then deletes
`output.*`, `temp/` and `*.output_ngless`, so to inspect a failure, rerun that command by hand.

**External tools** (samtools, bwa, minimap2, prodigal, megahit) are NOT bundled. The binary
finds them on `$PATH` or via per-tool overrides `NGLESS_SAMTOOLS_BIN`, `NGLESS_BWA_BIN`,
`NGLESS_MINIMAP2_BIN`, `NGLESS_PRODIGAL_BIN`, `NGLESS_MEGAHIT_BIN`. `pixi.toml` pins these
tools; CI and local runs get them via pixi:

```sh
pixi run --environment default bash -c 'NGLESS_BIN="$PWD/target/release/ngless" ./run-tests.sh'
```

Fuzzing (`fuzz/`, a separate cargo-fuzz crate; needs nightly and `cargo install cargo-fuzz`):
`fuzz/run.sh parse|validate [SECONDS]`. `parse` fuzzes the tokenizer + parser; `validate` runs
the whole `ngless -n` path in-process. Any panic, stack overflow or timeout is a bug: a bad script
must give a script error. Crashing inputs land in `fuzz/artifacts/<target>/`; add a unit test for
each fix. The parser memoises (packrat) and caps nesting at `parser::MAX_NESTING`, so that
pathological input can neither take exponential time nor overflow the stack downstream.

CI is `.github/workflows/build_rust.yml` (fmt check → release build → `cargo test` →
functional suite under pixi).

## ChangeLog, docs, commits

Update `ChangeLog` for any user-visible change (new/changed/removed functions, flags,
output, bug fixes) and for large internal changes. Add a bullet under the current unreleased
version block at the top, matching the existing tab-indented `* ...` style.

User documentation (published on readthedocs) lives in `docs/sources/`. Per `CONTRIBUTING.md`,
any change beyond the smallest also goes in `docs/sources/whatsnew.rst`. A change in behaviour
also goes in `docs/sources/backwards.md`: the project has a strong culture of strict backwards
compatibility, so a behaviour change needs a stated reason. `skills/SKILL.md` (plus
`skills/references/`) is a tracked Claude skill for writing `.ngl` scripts; keep it in sync
when the language changes.

Commit subjects start with an uppercase tag: `NEW`, `ENH`, `FIX`, `DOC`, `TST`, `RFCT`, `MIN`,
`CI`, `RLS`.

## Releases

A version bump (`RLS Version X.Y.Z` commit) touches: `Cargo.toml`, `pixi.toml` (`[package]`
version; differs from Cargo only for pre-releases, `-beta` vs `.beta`), `src/lib.rs`
(`VERSION_STR`, `VERSION_STR_LONG`, `DATE_STR` and their unit tests), `docs/sources/conf.py`,
`CITATION.cff`, `skills/SKILL.md`, this file, the `ChangeLog` (rename the unreleased block),
`docs/sources/whatsnew.rst`, `README.md`'s release-docs link, and the version in the header
line of `tests/citation-external-module/expected.stdout.txt` (the only test run without `--quiet`,
which hides the header).

## Architecture

The execution pipeline (mirrors the Haskell `DefaultMode` flow) is, in order:

**load → tokenize → parse → version gate (== 1.7) → type check → validate → transform → interpret**

Entry: `src/main.rs` → `lib.rs::run` (handles `--version*`, `--help`, `--check-install`,
`--print-path`, `--debug-parse`) → `cli.rs::run_cli` / `run_script` drives the pipeline above.

Front end:
- `tokens.rs` — tokenizer.
- `ast.rs` — AST types (`Expression`, `FuncName`, `NGLType`, `Block`, …).
- `parser.rs` — hand-written recursive-descent parser over the token stream (ports Parsec
  `NGLess/Parse.hs`; same AST, error *messages* not yet byte-identical).
- `types.rs` — type inference/checking; annotates each `Lookup` with its type.
- `validation.rs` — pure validation passes (semantic checks beyond typing).
- `modules.rs` — builtin function/method signatures and argument checks (`ArgCheck`), plus
  `NGLVersion`. `external_modules.rs` loads user `.ngm` external modules (see `Modules/`).

Transform & run:
- `transform.rs` — post-typecheck AST transforms. Notably `add_output_hash`, which computes an
  MD5 content hash injected as a hidden `__hash` arg (reported by `auto_comments=[{hash}]`). The
  hash only needs to be deterministic and content-addressed (it is an internal identifier), so it
  is computed from the `Debug` serialization of the rewritten AST — no Haskell-`Show` reproduction.
- `interpret.rs` — the interpreter (largest module). Evaluates the pure subset plus the
  file-backed FASTQ/SAM pipeline builtins (`fastq`, `paired`, `preprocess ... using |read|:`,
  `map`, `select`, `count`, `write`, `qcstats`, `collect`, sample loading, …).
- `values.rs` — runtime values (`NGLessObject`) and operators; includes `show_double`, a port of
  Haskell's `show :: Double -> String`. It formats numeric output (count tables, QC stats) and the
  committed `expected.*` baselines were produced with it, so changing it would churn those files.

Domain subsystems (called from the interpreter):
- `fastq.rs` / `compression.rs` — file-backed read sets, streaming FASTQ records, QC stats;
  transparent gzip/bzip2/zstd/plain I/O via `open_read` and `StreamWriter`.
- `sam.rs`, `mapper.rs`, `minimap2.rs`, `samtools.rs` — mapping and SAM/BAM handling.
- `count.rs`, `gff.rs`, `select.rs` — feature counting, GFF parsing, SAM record filtering.
- `paste.rs` — merging count tables (`collect()`, `__paste`): a streaming merge-join on the
  feature name, falling back to sorting the inputs on disk when they are not sorted.
- `extsort.rs` — bounded-memory (external) line sort, spilling sorted runs to temp files; used
  for minimap2's SAM output and by `paste.rs`.
- `reference.rs` — reference-database resolution / auto-download (tar + HTTP via `ureq`).
- `parallel.rs` — in-process compute parallelism: the `--jobs`/`--threads` thread config and
  `par_for_each_ordered` (order-preserving persistent worker pool, pipelined). Its callers
  (`preprocess`, `select`, `count`) have the calling thread only cut the input into raw blocks
  (`fastq::raw_fastq_chunks`, `sam::raw_sam_blocks`, which never splits a read group) and the
  workers parse them. The binary uses mimalloc as the global allocator (`main.rs`):
  glibc malloc's arena locks serialised the workers. Note the `.ngl` `parallel` module
  itself (`lock1`, `collect`) is implemented in `interpret.rs`/`modules.rs`/`transform.rs`.
- `batch.rs` — the `batch` standard module: reads scheduler env vars (`LSB_JOBINDEX`,
  `SGE_TASK_ID`, `SLURM_CPUS_PER_TASK`, …) to expose job-array constants and override the thread count.

Cross-cutting:
- `configuration.rs` — config-file + env + CLI settings (mirrors `Configuration.hs`).
- `lockfile.rs`, `tempfiles.rs`, `cleanup.rs` — lock files, temp-file management, and
  signal-driven cleanup. Only lock files are registered for removal on Ctrl+C / SIGTERM;
  temporary files are removed by `Drop` and so can be left behind when a signal kills the run.
- `output.rs`, `citations.rs`, `errors.rs`, `suggestion.rs` — run header/verbosity, citation
  collection, error types, and "did you mean" suggestions.
- `progress.rs` — single-line terminal progress bar with ETA (port of `Utils/ProgressBar.hs`);
  drawn via `output::transient_msg` for the download and bwa-mapping paths.
- `export.rs` — `--export-json` (mirrors `JSONScript.hs`).
- `report.rs` — end-of-run HTML report: a single self-contained, offline `index.html` built
  from `src/report/template.html` (embedded via `include_str!`, one `{{DATA}}` placeholder)
  plus `fq.tsv`/`mappings.tsv`.

`Modules/<name>.ngm/<version>/module.yaml` are external-module definitions (loaded by
`external_modules.rs`): the gene catalogs (IGC, OM-RGC, the mouse/pig/dog gut catalogs) and
`example-cmd`, which `Modules/Makefile` packages as a tarball.

## Output stability

The Rust build is now the sole implementation, so **byte-for-byte parity with the removed Haskell
binary is no longer a goal**. The `expected.*` files are still the regression gate: run the
functional suite whenever you change anything that affects output, and keep output *stable across
Rust releases* unless a change is intentional. Several code paths still reproduce Haskell's exact
formatting (numeric output via `show_double`, version/header strings, citation ordering, error exit
codes) simply because the committed baselines were produced that way and there is no reason to churn
them — but that is a convenience, not a hard constraint.

The `{hash}` auto-comment and parallel lock/stats directory names are an **internal, opaque content
hash**: it must stay deterministic and content-addressed, but its exact value is not meaningful and
may change (it did in the single-version cleanup). If you change how the hash is computed, regenerate
the handful of `expected.*` files that embed it (`tests/write-hash*`, `tests/same-hash-collect*`)
after confirming the only diff is the hash line.
