# NGLess: NGS Processing with Less Work

![NGLess logo](NGLess-logo-128x64.png) Ngless is a domain-specific language for
NGS (next-generation sequencing data) processing.

[![Build & test](https://github.com/ngless-toolkit/ngless/actions/workflows/build_rust.yml/badge.svg)](https://github.com/ngless-toolkit/ngless/actions/workflows/build_rust.yml)
[![MIT licensed](https://img.shields.io/badge/license-MIT-blue.svg)](https://raw.githubusercontent.com/hyperium/hyper/master/LICENSE)
[![Install with Bioconda](https://anaconda.org/bioconda/ngless/badges/version.svg)](https://anaconda.org/bioconda/ngless)
[![Install with Bioconda](https://anaconda.org/bioconda/ngless/badges/downloads.svg)](https://anaconda.org/bioconda/ngless)
[![Citation for NGLess](https://img.shields.io/badge/CITATION-DOI%3A10.1186%252Fs40168--019--0684--8-brightgreen.svg)](https://doi.org/10.1186/s40168-019-0684-8)


For questions and discussions, please use the [NGLess mailing
list](https://groups.google.com/forum/#!forum/ngless).

If you are using NGLess, please cite:

> _NG-meta-profiler: fast processing of metagenomes using NGLess, a
> domain-specific language_ by Luis Pedro Coelho, Renato Alves, Paulo Monteiro,
> Jaime Huerta-Cepas, Ana Teresa Freitas, Peer Bork, Microbiome (2019)
> [https://doi.org/10.1186/s40168-019-0684-8](https://doi.org/10.1186/s40168-019-0684-8)

![NGLess cartoon](docs/NGLess-cartoon.svg)

## Example

    ngless "1.6"
    input = paired('ctrl1.fq', 'ctrl2.fq', singles='ctrl-singles.fq')
    input = preprocess(input) using |read|:
        read = read[5:]
        read = substrim(read, min_quality=26)
        if len(read) < 31:
            discard

    mapped = map(input,
                    reference='hg19')
    write(count(mapped, features=['gene']),
            ofile='gene_counts.csv',
            format={csv})


For more information, check [the docs](https://ngless.readthedocs.io). We also have [a
YouTube
tutorial](https://www.youtube.com/playlist?list=PLn-ZqA9cHNdSsmVTojYL1lEcfh-J3Hdff)
on how to use NGLess and [SemiBin](https://semibin.rtfd.io/) together (but you
can learn to use NGLess independently of SemiBin).

## Installing

See the [install documentation](https://ngless.readthedocs.io/en/latest/install.html) for more
information.

### Bioconda

The recommended way to install NGLess is through
[bioconda](https://bioconda.github.io):

    conda install -c bioconda ngless 

### Using pixi

[pixi](https://pixi.sh) is an alternative to conda that installs NGLess into a
self-contained, per-project environment. The external tools NGLess drives (bwa,
minimap2, samtools, prodigal, megahit) are dependencies of the bioconda package,
so they are pulled in automatically. The
[`pixi_install_ngless.toml`](pixi_install_ngless.toml) file in this repository is
a ready-to-use example:

    [dependencies]
    ngless = ">=1.6.0,<2"

pixi only reads a manifest named exactly `pixi.toml`, so copy the example into a
fresh directory under that name:

    mkdir ngless-env && cp pixi_install_ngless.toml ngless-env/pixi.toml
    cd ngless-env

Then install and run it with:

    pixi install
    pixi run ngless --version

### From Source

Installing/compiling from source is also possible. Clone
[https://github.com/ngless-toolkit/ngless](https://github.com/ngless-toolkit/ngless)

NGLess is written in Rust and builds with a standard `cargo` toolchain:

    git clone https://github.com/ngless-toolkit/ngless
    cd ngless
    cargo build --release      # produces target/release/ngless

The external tools NGLess drives (`samtools`, `bwa`, `minimap2`, `prodigal`, `megahit`) are
**not** bundled: they are located on your `$PATH` (or via per-tool `NGLESS_<TOOL>_BIN`
environment variables). The pinned versions used for testing are declared in `pixi.toml`, so a
quick way to obtain them is [pixi](https://pixi.sh):

    pixi run --environment default target/release/ngless --version

## Running Sample Test Scripts on Local Machine

For developers who have successfully compiled and installed NGless, running the
test scripts in the `tests` folder would be the next line of action to have the
output of sample test cases.

    cd tests

Once in the `tests` directory, select any of the test folders to run NGless.

For example, here we would run the `regression-fqgz` test:

    cd regression-fqgz
    ngless ungzip.ngl

After running this script open the newly generated folder `ungzip.ngl.output_ngless` and view the template in the **index.html** file.

For developers who have done this much more datasets for testing purposes can be referenced and used by reading these documentation links:
**[Human Gut Metagenomics Functional & Taxonomic Profiling](https://ngless.readthedocs.io/en/latest/tutorial-gut-metagenomics.html#)**
**[Ocean Metagenomics Functional Profiling](https://ngless.readthedocs.io/en/latest/tutorial-ocean-metagenomics.html)**
**[Ocean Metagenomics Assembly and Gene Prediction](https://ngless.readthedocs.io/en/latest/tutorial-assembly-gp.html)**


## Implementation (Rust)

NGLess was originally written in Haskell and has been reimplemented in Rust; the Haskell
implementation was removed at the 1.6 release. The Rust sources live at the repository root
(`Cargo.toml`, `src/`). See [`rust-migration.md`](rust-migration.md) for the current status and
known gaps.

This build supports a single language version: scripts must declare `ngless "1.6"` (any other
version, including `"1.5"`, is an error).

### Build & test

    cargo build --release      # produces target/release/ngless
    cargo test                 # unit tests
    cargo fmt --all -- --check  # formatting is enforced in CI

### Functional test suite

Each `tests/` directory contains one or more scripts and committed `expected.*` files; the harness
runs ngless and compares the actual output against them. Most baselines were originally produced
by the Haskell binary, and the suite keeps output stable across releases (byte-for-byte parity
with Haskell is no longer a goal). Point the harness at the build via `NGLESS_BIN` (it needs the
external tools on `$PATH`; `pixi run --environment default` provides the pinned versions):

    NGLESS_BIN=target/release/ngless ./run-tests.sh          # all tests
    NGLESS_BIN=target/release/ngless ./run-tests.sh regression   # only tests/regression*

## More information

- [Full documentation](https://ngless.readthedocs.io)
- [Frequently Asked Questions (FAQ)](https://ngless.readthedocs.io/en/latest/faq.html)
- [ngless mailing list](https://groups.google.com/forum/#!forum/ngless)
- [What's new log](https://ngless.readthedocs.io/en/latest/whatsnew.html)
- [NGless 1.6.2 Release Documentation](https://ngless.readthedocs.io/en/latest/whatsnew.html#version-1-6-2)

## Authors

- [Luis Pedro Coelho](https://luispedro.org) (email: [luispedro@big-data-biology.org](mailto:luispedro@big-data-biology.org)) (on twitter: [@luispedrocoelho](https://twitter.com/luispedrocoelho))
- Paulo Monteiro
-  Renato Alves
- [Ana Teresa Freitas](https://web.tecnico.ulisboa.pt/ana.freitas/)
-  Peer Bork

