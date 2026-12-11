# Reproducible Computation With NGLess

NGLess has several builtin features to make it easier to achieve reproducible
research.

The NGLess script describes the whole computation: which inputs are used, how
they are processed, and which outputs are produced. Most command line and
configuration options only change *how* the computation is run (how many
threads are used, what is printed on the console, where intermediate files are
saved, &c), not its results.

The version annotations that NGLess requires also enhance reproducibility while
allowing us to update NGLess going forward.

## What the script does not capture

The script is not, by itself, a complete record of a computation. To reproduce
a result exactly, you also need to keep track of the following:

- **The input data.** Input files, reference packs, and modules are referred to
  by name. If a file is changed in place, the script does not change.
- **Script arguments and the environment.** `ARGV`, the job-array variables
  used by the `batch` module, search paths, the module search directories, and
  the `NGLESS_*_BIN` tool overrides can all change which inputs or which
  programs are used.
- **External tools.** BWA, minimap2, samtools, prodigal, and megahit are taken
  from your environment (see [the list of software used](software.md)), so the
  version that is used is the one installed there. Using a pinned environment
  (for example, with conda/bioconda or pixi) is recommended.
- **The NGLess release.** The `ngless "1.6"` header pins the language version,
  but not the exact NGLess release. Bug fixes in patch releases can change
  results (for example, operator precedence was corrected in 1.6.1; see
  [backwards compatibility](backwards.md), which lists every such change).
  Record the output of `ngless --version` alongside your results.
- **Subsampling.** The `--subsample` option deliberately processes only part
  of the data, so its results are not those of a full run.

## Annotate results with input script

The `write()` function call supports the argument `auto_comments` which will
add (as comments) meta information to the output. In particular, you can use
the `{script}` auto comment to add the script to your output. For example:

    ngless '1.6'
    mapped = samfile('input.bam')

    counted = count(mapped, features=['seqname'])
    write(counted,
            ofile='output.txt',
            auto_comments=[{script}]) # <<<< ADD SCRIPT

This will add the script to your output. Thus, it will be easy to see how the
output was generated.

You can also use `{date}`, which will output a string with the date in which
the script was run (note that the result is no longer reproducible at the Byte
level as each run will contain a different date/time). Finally, the `comment`
argument allows for any free text string:

    write(counted,
            ofile="output.txt",
            comment="For my awesome Science publication",
            auto_comments=[{script}])

Finally, you can use the magical `{hash}` auto comment:

    write(counted,
            ofile="output.txt",
            comment="For my awesome Science publication",
            auto_comments=[{script}, {hash}])

This will add a hash string to the output describing the computational path to
compute the result. This is smarter than a simple hash of the script as it does
not consider code that is not necessary to generate the script or elements such
as variable names (i.e., if you change the variable names, the hash will stay
the same as it is the same computational path).

The hash covers the script's computation (and the language and module
versions), but not the *contents* of the input files, the versions of the
external tools, or the NGLess release. Two outputs with the same hash were
computed in the same way, but not necessarily from the same data or with the
same tools. The exact value of the hash may also change between NGLess
releases, so it should not be used as an archival identifier.

The `collect()` function also support the same arguments.

