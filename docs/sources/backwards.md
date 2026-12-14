# List of language changes

Every NGLess script declares a language version on its first line. This page
documents the changes in behaviour introduced by each version so that you can
understand what a script written for an older version expected.

Note that, since 1.6.0, NGLess supports exactly one language version: `1.7` in
NGLess 1.7. Older versions are documented here for reference, but scripts must
be updated to declare `ngless "1.7"` to run.

## NGLess 1.7

- Scripts declare `ngless "1.7"`, and built-in modules are imported at
  version `1.7` (`import "parallel" version "1.7"`). `ngless "1.6"` (and
  older) scripts are rejected: the changes below can change the results of a
  1.6 script, so its version declaration must be updated on purpose. Built-in
  modules imported at `1.6` still load, with a deprecation warning.
- The run header lists the citations declared by external modules, and
  `map()` cites only the mapper it uses (since NGLess 1.7). Before, external
  module citations were ignored, even though the module documentation said
  they were printed, and every `map()` cited BWA, even with
  `mapper='minimap2'`. Only the header (and the HTML report) changes; results
  are unaffected.
- Malformed input is an error (since NGLess 1.7), so results are not silently
  computed from data NGLess cannot interpret. FASTQ records must start with an
  `@` header line and have a `+` separator line, and their quality characters
  must be valid for the encoding (`!` to `~` for Sanger, `;` to `~` for Solexa);
  SAM records must have valid integer fields and CIGAR strings. Previously,
  some of these inputs were accepted and others crashed NGLess. Also,
  `filter(min_identity_pc=...)` fails on an aligned read without an `NM` tag:
  before, its identity was taken to be 0, so it was silently dropped (or kept,
  with `reverse=True`). Mappers (bwa, minimap2) always output the `NM` tag.
  Paired-end mate files with different numbers of reads are rejected by
  `preprocess`: before, the extra reads of the longer file were silently
  dropped (`map` already rejected them).
- Integer arithmetic is exact (since NGLess 1.7). An integer result that does
  not fit in 64 bits (`+`, `-`, `*` or unary `-`) is an error; before, it
  silently wrapped around (`9223372036854775807 + 1` was
  `-9223372036854775808`). Comparisons involving integers are exact; before,
  integers were converted to doubles first, so distinct integers above 2^53
  could compare equal. Integer literals outside the 64-bit range are reported
  as errors; before, NGLess crashed. Only values far beyond those found in
  sequencing data (read lengths, counts) are affected.
- `lock1`, `run_for_all`, `run_for_all_samples` and `collect` reject a list
  with two entries that would be stored under the same file name (since NGLess
  1.7): `/` and `\` are replaced by `_` in lock file names, so `a/b` and `a_b`
  collide. A list with a repeated entry is also rejected. Before, the
  colliding entries shared a lock and `collect()` partial file, so once one had
  been processed, the other was silently skipped and its column in the
  `collect()` output repeated the first one's results. Lock file names are
  unchanged, so runs started with an earlier version can be resumed.
- Using the variable of a block (the `r` in `preprocess(...) using |r|:`)
  after the block is an error when the script is checked (since NGLess 1.7),
  so `ngless -n` reports it. Before, such a script passed validation and only
  failed when the line was run. A block whose body is not indented more than
  its `if`/`else`/`using` line is still accepted, with a warning: its
  structure is ambiguous, so it may become an error in a later version.
- `count()` with a `functional_map` normalizes by gene length per gene, as
  MOCAT does (since NGLess 1.7): a feature's `{normed}` value is the sum, over
  the genes annotated with it, of each gene's count divided by its length.
  Before:
  - `normalization={scaled}` and `normalization={fpkm}` did not divide by
    length at all, so `{scaled}` returned the raw counts and `{fpkm}` was not
    length-normalized, contrary to their documentation.
  - `normalization={normed}` divided the feature's total count by the summed
    length of *all* the genes annotated with it, including genes with no reads.
    This made the value of a function depend on how many genes the catalog
    has for it, and could reverse the order of two functions' abundances.
  - `multiple={dist1}` distributed multi-mappers in proportion to the raw
    counts of the uniquely assigned inserts, instead of the length-normalized
    counts (which it uses with a GFF file or `features=['seqname']`).

  Normalizing now fails if a gene with reads has no length (no `@SQ` line) in
  the SAM header, instead of silently not normalizing. `normalization={raw}`
  without `dist1` is unchanged, as are counts with a GFF file or
  `features=['seqname']`.
- `count()` with `normalization={scaled}` or `normalization={fpkm}` writes
  a zero row for every feature when no read is assigned to any feature (for
  example, an empty or all-unmapped sample), as it does with the other
  normalizations (since NGLess 1.7). Before, the counts were computed as NaN
  (a division by zero) and these rows were silently left out of the output,
  even though `discard_zeros` defaults to false.
- An `else` belongs to the `if` at the same indentation, as in Python (since
  NGLess 1.7). Before, in
  ```
  if a:
      if b:
          ...
  else:
      ...
  ```
  the `else` was attached to the inner `if b:`, contrary to the documented
  behaviour (and to how the script reads), so the wrong branch could be
  executed. Scripts without nested conditionals are not affected.
- `\r` in a string is a carriage return (since NGLess 1.7), as documented.
  Before, it was the letter `r` (`\r` was handled like an unknown escape).
- Some mistakes are now validation errors (since NGLess 1.7): `</>` applied to
  anything other than two strings, indexing a read with a single position
  (`read[5]`; reads can only be sliced), and slicing a list (`xs[0:2]`). These
  always failed at runtime, but a script with one of them in a branch that was
  never executed used to run.
- `count()` with a `gff_file` follows htseq-count (since NGLess 1.7). Before:
  - A read was taken to cover as many reference positions as its sequence has
    bases, starting at its alignment position. Soft-clipped bases and
    insertions moved the end of the read too far (so reads could be counted for
    a neighbouring feature), and deletions and skipped regions moved it too
    short (so reads could be missed). Now, a read covers the reference positions
    its CIGAR string aligns (`M`, `=` and `X`); deletions and skipped regions
    are gaps. Records without a sequence (`SEQ` of `*`, as mappers often
    report secondary alignments) were treated as covering a single point.
  - With paired-end reads, each mate was considered on its own strand, so a
    pair overlapping a feature on either strand was counted with
    `sense={sense}` (and `{antisense}`). Now, the second mate counts on the
    strand opposite to the one it aligns to, so both mates carry the strand of
    the first mate (as in htseq-count and featureCounts).
  - With the `{intersection_non_empty}` and `{intersection_strict}` modes, the
    feature sets of the two mates were computed separately and combined. Now,
    the positions of both mates are handled together, as documented.
  - `{intersection_strict}` only counted a read that was within a single GFF
    line. Now, as documented, it counts it for every feature covering all its
    positions, even if they are spread over several lines with the same
    identifier.
  - An unmapped record placed at its mate's position (as mappers report them)
    was counted as if it were aligned there.

  Counts using `features=['seqname']` or a `functional_map` are not affected.
- Packaged module references are installed in `References/<name>-<name-version>`
  (since NGLess 1.7), instead of `References/<name>`, and must contain the
  annotation files their `module.yaml` declares. Before, `name-version` was
  ignored, so a pack installed for an older version of a module was used
  without checking it, and `has-gtf`/`has-mapfile` were ignored (counting
  always looked for a GTF file). Packs installed by earlier versions are
  downloaded again.
- The experimental `--export-cwl` option was removed (since NGLess 1.7). The
  CWL tool descriptions it generated were incomplete and did not follow the CWL
  specification, so they could not be used in a workflow. It was only available
  with `--experimental-features`, which documents that such features may change
  at any time.
- Each run replaces the HTML report directory (`<script>.output_ngless`, or
  the directory given with `-o`/`--html-report-directory`) (since NGLess 1.7).
  Before, if the directory already contained an `index.html`, the report was
  not written at all, so after a rerun it still showed the previous run's
  script and statistics as if they were current. Copy a report elsewhere (or
  use a different `-o` directory) to keep it.
- Expressions may be nested at most 256 levels deep (since NGLess 1.7). Each
  level of parentheses, lists, function arguments, `not`, and `if`/`using`
  blocks counts, as does each operator in a chain such as `a + b + c`; a deeper
  script is a parse error. Before, there was no limit, but parsing took
  exponential time in the nesting of brackets and parentheses, and thousands of
  levels (including a long chain of `+`) crashed NGLess.
- A module version must be a plain directory name (since NGLess 1.7): it
  cannot be empty, `.` or `..`, or contain `/`, `\` or control characters. A
  known module (such as `igc`) is only downloaded for a version made of
  letters, digits, `.`, `_`, `-` and `+`. Before, the version was used as is,
  so it could name a directory outside the modules directory.
- `-q`/`--quiet` (and `-v quiet`) hide the run header, that is, the version
  banner and the list of citations printed to standard output (since NGLess
  1.7). Before, quiet verbosity only silenced the messages printed to standard
  error. To keep the header, do not use `--quiet`; to hide only the header,
  use `--no-header`. The citations are also listed in the HTML report.
- The values of the `{hash}` auto-comment (and of the `parallel` module's lock
  directory names) changed, as the version declaration is part of the hashed
  script. They remain deterministic, but are not meant to be stable across
  versions.
- `as_reads` outputs every read that has a sequence in the SAM/BAM file
  (since NGLess 1.7). Before, a read with a supplementary alignment (SAM flag
  `0x800`) was silently dropped, and a single-end read with a secondary
  alignment that included the sequence was dropped as well. Each read is now
  taken from its primary alignment (or, if that has no sequence, from a
  secondary alignment); supplementary alignments are never used, as their
  sequence may be hard-clipped.

## NGLess 1.6

- NGLess is now based on a [Rust implementation](rust.md) (previous versions
  were written in Haskell). Update your version declaration to `ngless "1.6"`;
  earlier versions are no longer supported.
- Binary operators follow the usual precedence rules and group to the left
  (since NGLess 1.6.1; see [the language description](Language.md)). Before,
  they had no relative precedence and grouped to the right, so `2 * 3 + 1` was
  8 (it is now 7). The binary subtraction operator (`-`) was also added in
  1.6.1.
- SAM lines with only the 11 mandatory columns (no optional fields) keep their
  qualities (since NGLess 1.6.2). Before, the qualities were read as an
  optional field, so `as_reads()` produced reads with empty qualities and
  `select` wrote such lines back with an empty `QUAL` column followed by the
  qualities. SAM files produced by mappers always include optional fields and
  are not affected.
- The deprecated `strand` argument to `count()` was removed (use `sense`).
- `import "motus"` and `import "soap"` are rejected (use the [external mOTUs
  module](motus3.md) with `local import`).
- The values of the `{hash}` auto-comment (and of the `parallel` module's lock
  directory names) changed. They remain deterministic, but are not meant to be
  stable across versions.

## NGLess 1.4

- The old `motus` module (which supports only motus version 1, which is [a
  reference from 2013](https://www.nature.com/articles/nmeth.2693)) is not
  supported any more. Upgrade to the new [external motus
  module](https://github.com/ngless-toolkit/ngless-contrib/tree/master/motus.ngm)
  if possible.
- `write()` returns the filename used. Before this, it returned nothing.

## NGLess 1.1

- The way that CIGAR sequence lengths are computed has changed to match
  samtools. This implies that the computation of `min_match_size` and
  `min_identity_pc` have slightly changed.
- `countfile` reorders its input if necessary.
- The `count` function now accepts multiple lines of comments at the top of its
  `functional_map` arguments.
- `count()` uses the `sense` argument for strand-specific data. Older scripts
  may use the deprecated boolean `strand` argument, where `strand=True` maps to
  `sense={sense}` and `strand=False` maps to `sense={both}`.
- Older Haskell releases of the `mocat` module exposed `coord_file_to_gtf()` to
  convert MOCAT `.coord` files to GTF. This helper is not part of the current
  Rust standard module surface.

## NGLess 0.8

- The `select` handles a strange corner case differently (it was arguably wrong
  before, but affects very few reads).

## NGLess 0.6

- The `count` function now defaults to `include_minus1` being true.

## NGLess 0.5

- The `preprocess` function now modifies its argument. Older code using

```python
preprocess(input) using |r|:
    ...
```
is automatically treated as:


```python
input = preprocess(input) using |r|:
    ...
```
