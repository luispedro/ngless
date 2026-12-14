====================
What's New (History)
====================

Version 1.7.0
-------------

*Not yet released*

**Language version 1.7:** scripts must now declare ``ngless "1.7"``, and
built-in modules are imported at version ``1.7`` (for example, ``import
"parallel" version "1.7"``). Several changes in this release can change the
results of a script (see :doc:`backwards`), so ``ngless "1.6"`` scripts are
rejected and must be updated. Built-in modules imported at version ``1.6``
still load, with a deprecation warning.

**Memory and speed:** several code paths that read a whole file into memory now
stream it instead.

* Checking that the ``features`` requested from a ``functional_map`` exist
  (done before the script runs) now reads only the header of the map, instead of
  decompressing the whole file.
* ``--subsample`` no longer loads each input FASTQ file into memory: it reads
  only as far as needed for the sample (at most 25,000 reads per file). On a
  1.5 GB gzipped file, this went from 20 seconds and 5.3 GB of memory to 0.1
  seconds and 17 MB. The sampled reads are the same.
* ``map`` with ``mapper='minimap2'`` no longer holds the reads or minimap2's
  output in memory: the reads are streamed to minimap2, and its output is sorted
  on disk when it is large. On 2 million read pairs (1.5 GB of SAM), peak memory
  went from 3.8 GB to 0.7 GB (what minimap2 itself uses). The output is the same.
* Low memory mode (``map(..., block_size_megabases=...)``) now merges the
  results from the different blocks while streaming. Previously, it loaded them
  all into memory, which could use more memory than the mapping itself. On
  500,000 read pairs mapped against five blocks, peak memory went from 5.3 GB to
  0.87 GB (what bwa itself uses). The output is the same.
* ``collect()`` no longer loads every sample's counts into memory to merge them,
  so its memory use does not grow with the number of samples or features.
  Merging 300 samples with 100,000 features each went from 20 seconds and 2.8 GB
  of memory to 2 seconds and 52 MB. The output is the same.
* Writing gzip output (``.gz``) now uses multiple threads (``-j``). On a
  paired-end sample with ``-j8``, preprocessing and writing gzipped reads went from
  133 to about 75 seconds. Files are about 0.06% larger. The output is still a
  standard gzip file with the same content, and the bytes do not depend on the
  number of threads.
* When the result of ``preprocess`` is only written out (by a single later
  ``write``), ``preprocess`` now writes its temporary files already compressed
  in the output's format (for example, gzip for ``.fq.gz``), and ``write`` just
  moves them into place. Previously, they were compressed with zstd, then
  decompressed and recompressed by ``write``. The output files are the same.
* ``map`` is faster: the reads are sent to the mapper in large buffered writes
  (previously, one system call per line). On 2 million read pairs with ``-j8``,
  bwa went from 93 to 86 seconds and minimap2 from 38 to 33 seconds.

**GFF counting:** ``count`` with a ``gff_file`` now places each read on the
reference using its alignment (CIGAR string), and handles the ``mode`` and
``sense`` options as htseq-count does. Previously, reads with clipped bases,
insertions, deletions or skipped regions could be counted against the wrong
features (soft clipping is common at the ends of contigs). With paired-end data,
``sense={sense}`` (and ``{antisense}``) now selects pairs by the strand of the
first mate: before, a pair was counted for features on either strand. See
:doc:`backwards`.

**Functional profiles:** ``count`` with a ``functional_map`` (such as the KEGG
or eggNOG features of a gene catalog) now normalizes by gene length per gene,
as MOCAT does: a feature's ``{normed}`` value is the sum, over its genes, of
each gene's count divided by its length. This fixes ``normalization={scaled}``
and ``normalization={fpkm}``, which did not normalize by length at all with a
``functional_map`` (``{scaled}`` gave the raw counts). It also changes
``{normed}``, which divided by the summed length of all the genes of a
feature, including those with no reads, and ``multiple={dist1}``, which now
distributes multi-mappers by length-normalized counts. See :doc:`backwards`.

**Citations:** the citations declared by external modules (with ``citation:``
or ``citations:`` in their ``module.yaml``) are now listed in the header that
NGLess prints when a script starts. Previously, they were ignored. ``map`` now
cites only the mapper it uses: with ``mapper='minimap2'``, the BWA paper is no
longer listed. The citations are also recorded in the HTML report, both in the
page and as a ``citations.txt`` file. See :doc:`backwards`.

**Input validation:** malformed FASTQ and SAM input is now reported as an error
(naming the offending record) instead of being accepted or crashing NGLess.

* FASTQ records must have a header starting with ``@``, a separator line
  starting with ``+``, a sequence of printable characters, and quality
  characters that are valid for the encoding. Previously, for example, a quality
  line of spaces with ``encoding={64}`` crashed NGLess when computing the
  quality statistics, and records with broken header or separator lines were
  silently accepted.
* SAM records must have valid integer fields and CIGAR strings. Malformed
  optional tags (such as ``NM:i`` with no value) no longer crash ``filter``.
* ``filter(min_identity_pc=...)`` now reports an error for an aligned read
  without an ``NM`` tag (whose identity cannot be computed), instead of
  silently treating it as identity 0. See :doc:`backwards`.
* Paired-end input whose two mate files have a different number of reads is an
  error in ``preprocess``. Previously, processing silently stopped at the end
  of the shorter file, and the extra reads of the longer one were lost (while
  still being counted in the input QC statistics).

**Error messages:** errors point at the problem more precisely, and some mistakes
that were silent now give a warning.

* Parse errors give the line and column of the mistake, what was expected, and
  the offending line of the script, with hints for common mistakes (``elif``,
  ``=`` instead of ``==``, a missing or unquoted ``ngless "1.6"`` line).
  Previously, they reported only the start of the statement, using internal
  names (``unexpected token Some(Indent(6))``).
* Type errors show types and expressions as they are written in NGLess
  (``[String]``, ``len(r) < "45"``).
* Calling ``lock1``, ``load_mocat_sample`` or ``samtools_sort`` without
  importing their module suggests the ``import`` line.
* Using the block variable of ``preprocess(...) using |r|:`` after the block is
  caught when the script is checked (including by ``ngless -n``).
* Errors in input files name the file (and, for GFF files, the line); a FASTA
  file passed to ``fastq()`` and a ``.gz`` file that is not gzip-compressed are
  reported as such. Errors that occur while the script runs say which line of
  the script was executing.
* New warnings: the reads of two paired-end files have different names (the
  files are probably not mates, or are not in the same order); ``count()`` is
  asked for a feature type or attribute that the GFF file does not contain; an
  unknown key in the configuration file or in a ``module.yaml``; and a block
  whose body is not indented.
* Type checking reports all independent errors at once, instead of stopping at
  the first unknown function.
* Misspelled command-line options get a suggestion; a missing temporary
  directory is reported before the run starts; a failed external tool says how
  it failed (for example, killed by the system for using too much memory).
* New warnings for ``write()``: reads written to a file whose name does not
  end in a FastQ extension (such as ``.sam``), and two calls writing to the same
  file.
* Error messages are no longer coloured when colour is disabled (for example,
  when stderr is redirected to a file).

**Parallel module:** ``lock1``, ``run_for_all``, ``run_for_all_samples`` and
``collect`` reject a list in which two entries would be stored under the same
lock file name (``/`` and ``\`` are replaced by ``_``, so ``a/b`` and ``a_b``
collide) or in which an entry is repeated. Previously, the two entries shared a
lock: once one had been processed, the other was silently skipped, and
``collect()`` reported the same results for both. See :doc:`backwards`.

**Downloads:** references and external modules are installed atomically: the
archive is unpacked into a private directory, checked, and only then moved into
place. An interrupted or failed download no longer leaves a partial reference
that later runs would use as if it were complete, and several NGLess processes
can download different modules at the same time without interfering.
Processes downloading the *same* reference or module also no longer interfere:
the lock that makes the others wait expired after five minutes but was only
refreshed every ten, so a slow download could be taken over by a second
process, and both would install the same package at once. Lock files are now
refreshed well before they expire, carry an owner token so a process never
removes another's lock, and a download checks it still holds its lock before
installing.

**Language:** the language now works as documented in a few places where it did
not, and more mistakes are caught when the script is checked, before it runs
(instead of failing with an internal error, possibly after hours of
processing). See :doc:`backwards`.

* An ``else`` belongs to the ``if`` at the same indentation, as in Python.
  Previously, after a nested ``if``, it was attached to the innermost ``if``,
  and an ``if``/``else`` inside another block did not parse.
* ``read[:]`` (the whole read) works; it failed at runtime.
* ``"\r"`` is a carriage return, as documented (it was the letter ``r``).
* ``</>`` must be applied to two strings, indexing a read with a single
  position (``read[5]``) and slicing a list (``xs[0:2]``) are errors: all of
  them used to pass validation and then fail at runtime.
* Integers are exact 64-bit values. Arithmetic that overflows is an error (it
  silently wrapped around), comparisons no longer round large integers (so
  ``9007199254740992 == 9007199254740993`` was true), and an integer literal
  that is too large is reported with its position (NGLess crashed).
* A variable that is assigned only in some branches of an ``if`` and used
  afterwards gets a warning. If, at runtime, it has no value, the error says so
  (it used to be reported as an internal error in NGLess).

**Inline scripts:** a script passed with ``-e`` can import modules without
declaring the version (which was already optional for inline scripts that do not
import any module). For example::

    ngless -e 'import "samtools" version "1.7"
    write(samtools_sort(samfile("file.bam")), ofile="sorted.bam")'

Script files must still start with ``ngless "1.7"``.

**Paired-end output:** paired-end reads can be written to files ending in
``.fastq`` (and ``.fastq.gz``, ...) and to xz or zstd compressed files
(``.fq.xz``, ``.fq.zst``). Before, only ``.fq``, ``.fq.gz`` and ``.fq.bz2``
were accepted, and the other names failed when the script reached the ``write``
call. Writing paired-end reads to ``STDOUT`` (which ``ngless -p`` does when the
script ends with a read set) explains how to write them as interleaved FastQ
instead.

**Fixes:**

* ``as_reads`` dropped every read that had a supplementary alignment (the
  extra records that mappers such as bwa output for chimeric reads): about 10%
  of the reads in the bwa output used in the NGLess tests. Each read is now taken
  from its primary alignment, and supplementary alignments (whose sequence may
  be only part of the read) are never used. Reads that have no sequence in the
  SAM/BAM file are now reported in a warning. See :doc:`backwards`.
* Writing to ``STDOUT`` (which ``ngless -p`` also does) no longer truncates the
  file that standard output is redirected to. Before, ``ngless -pe '...' >>
  results.txt`` overwrote ``results.txt`` instead of appending to it, and
  anything written to standard output before (for example, by ``println``,
  or by the commands before ``ngless`` in ``{ ...; } > file``) was lost.
  Writing to a pipe was not affected.
* Function calls such as ``fastq(...)`` can be nested in other expressions,
  for example ``input = preprocess(fastq('reads.fq')) using |read|: ...`` or
  ``fastq('reads.fq').name()``. Before, these scripts were accepted by ``ngless
  -n``, but failed when run, with a message saying that the function was not
  implemented.
* FASTQ input can come from a stream: ``fastq(STDIN)`` when standard input is
  a pipe, a named pipe, or a process substitution (for example, ``ngless
  script.ngl <(zcat reads.fq.gz)`` with ``fastq(ARGV[1])``). Before, a pipe on
  standard input failed with an error about a malformed FastQ record (the input
  is read more than once), and named pipes and process substitutions were
  reported as files that do not exist. Passing a directory where a file is
  expected is now reported as such.
* With ``--subsample``, writing to ``STDOUT`` (including with ``ngless -p``)
  failed, as the ``.subsampled`` suffix that is added to output files was also
  added to ``STDOUT``.
* Parsing no longer takes exponential time with nested brackets or parentheses
  (a line with 20 nested ``[`` used to take minutes), and a script with very
  deeply nested expressions (thousands of levels) is an error instead of
  crashing NGLess with a stack overflow. Expressions may now be nested at most
  256 levels deep. See :doc:`backwards`.
* The version of an imported module is checked before it is used to find the
  module (or download it). It was used as is in a path and in the download URL,
  so an ``import`` with a version such as ``"../../x"`` could look for, or
  download, a module outside the modules directory.
* The value of a command-line option is no longer mistaken for a flag. For
  example, ``ngless -e --version`` printed the version instead of running the
  (invalid) inline script ``--version``, and an inline script or output
  directory named like ``--download-demo`` switched to that mode.
* ``-q``/``--quiet`` (or ``-v quiet``) now also hides the run header (the
  version banner and citations), which was still printed to standard output.
  See :doc:`backwards`.
* Rerunning a script replaces its HTML report (``<script>.output_ngless``, or
  the ``-o``/``--html-report-directory`` directory). Previously, once the
  directory contained a report, later runs left it untouched, so it silently
  kept showing the first run's script and QC statistics (for example, after the
  input files changed). The ``index.html`` file is now written after all the
  other report files, so a run that fails while writing the report does not
  leave one that looks complete. See :doc:`backwards`.
* ``count`` with ``normalization={scaled}`` or ``normalization={fpkm}``
  reports zero counts when no read is assigned to any feature (for example, an
  empty or all-unmapped sample). Previously, these rows were silently missing from
  the output (only the ``-1`` row was written). See :doc:`backwards`.
* Packaged references declared by external modules (``rtype: 'packaged'``) now
  use the annotation that the module declares: with ``has-mapfile: true``,
  ``count`` uses the functional map in the pack. Previously, it always looked
  for a GTF file, so counting failed. A download must contain the declared
  files, and an installed pack that does not is reported as an error. Packs are
  now installed in a directory that includes their ``name-version``, so a new
  version of a pack is downloaded instead of an older install being used. See
  :doc:`backwards`.
* When two variables shared the same files (for example, after ``y = x`` or
  ``g = group([x], name='s')``), writing one of them could move the files away,
  so writing the other one afterwards failed with "No such file or directory".
* The final ``write`` of a variable that was reassigned after loading (as in
  ``input = preprocess(input) ...``) now moves the temporary files into place
  instead of copying them.

**Removed:** the experimental ``--export-cwl`` option was removed. The CWL tool
descriptions it generated were incomplete (inputs could be missing) and did not
follow the CWL specification, so they could not be used in a CWL workflow. If
you are interested in exporting NGLess scripts to CWL, please email us at
ngless@googlegroups.com. The :doc:`command line wrappers
<command-line-wrappers>` still come with CWL tool descriptions. See
:doc:`backwards`.

Version 1.6.2
-------------

*Released on December 8 2026*

Performance release. Upgrading from 1.6.1 is recommended; scripts do not need
to be changed.

**Performance:** multi-threaded runs (``ngless -j N``) are much faster. The
output does not change: it is the same at any thread count, and the same as
in 1.6.1.

* ``preprocess``: on a paired-end sample with ``-j8``, wall time went from
  1m46s to 13s. The reads are now parsed on the worker threads (previously, a
  single thread parsed all of them), and NGLess now uses the mimalloc memory
  allocator (with the system allocator, the threads spent most of their time
  waiting on each other). The input QC statistics are now collected in the same
  pass, instead of reading every input file one more time. gzip decompression
  is also faster.
* ``select`` and ``count``: the SAM/BAM records are now parsed on the worker
  threads. On an 8M-record BAM file with ``-j8``, ``select`` went from 8.9s to
  3.8s and ``count`` from about 1 minute to 43s (most of the remaining time is
  spent loading the GFF annotation, which is not yet parallelised).
* ``select ... using |mr|:`` (the block form of ``select``), which used to run
  on a single thread, now runs in parallel: 33s to 8.8s on the same file.
* Intermediate files are compressed with multi-threaded zstd.

**Note on 11-column SAM files:** the output changes for SAM files whose lines
have only the 11 mandatory columns (no optional fields). Their qualities were
read as if they were an optional field, so ``as_reads()`` produced reads with
empty qualities, and ``select`` wrote the lines back with an empty ``QUAL``
column followed by the qualities (which is not valid SAM). Such lines are now
read correctly and written back unchanged. SAM files produced by mappers always
include optional fields, so they are not affected.

**Fixes and improvements:**

* ``ngless -p`` now prints plain values (e.g., ``ngless -pe '1 + 2'`` prints
  ``3``), and ``write()`` accepts plain values when writing to ``STDOUT``.
* User configuration files now take precedence over ``/etc/ngless.conf`` (see
  `configuration <configuration.html>`__).
* ``--export-cwl`` once again generates the inputs of the CWL tool from the
  script's use of ``ARGV``.
* The documentation was brought up to date with the current version
  (configuration, reference installation, tutorials, function reference).
* A missing command-line argument (e.g., ``ARGV[2]`` when only one argument
  was given) is now reported before the script starts running, instead of when
  ``ARGV[2]`` is finally used (possibly after a long ``preprocess``).
* Out-of-range list index errors now show the list and its valid indices (a
  long list is abbreviated to its first and last elements). For ``ARGV``, the
  error explains that ``ARGV[0]`` is the script name and how many arguments
  were given.

For the complete list, see the ``ChangeLog``.

Version 1.6.1
-------------

*Released on September 18 2026*

Bug-fix release.

**Behaviour change:** binary operators now have the usual precedence and are
left-associative, as in Python: ``*`` binds tighter than ``+``/``-``/``</>``,
which bind tighter than the comparisons (``< > <= >= == !=``), and ``not``
binds loosest. Previously, operators had no relative precedence and grouped to
the right, so ``2 * 3 + 1`` evaluated to 8 (it is now 7). Expressions such as
``x - 1 > 0`` or ``len(x) + 1 == n``, which used to be type errors, now work.

**Fixes and improvements:**

* Added the binary subtraction operator (``-``). It was documented, but
  ``x = 5 - 3`` silently parsed as ``x = 5`` followed by a stray ``-3``.
* A bare expression used as a statement (such as that stray ``-3``) is now
  reported as a script error by validation (including ``ngless -n``) instead of
  as an internal error.
* Arithmetic on doubles: unary minus (``-3.5``) and adding two doubles now work,
  and mixing integers and doubles consistently yields a double.
* Fixed exponential type-checking time for long operator chains (e.g., building
  a path from many ``+``-joined pieces).
* A ``;`` inside a ``#`` or ``//`` comment no longer ends the comment (the rest
  of the line was being treated as code).
* ``write()`` uses constant memory when recompressing FASTQ output (e.g.,
  writing the result of ``preprocess`` to a ``.fq.gz`` file).
* ``ngless --check-install`` now checks that the external tools (samtools, bwa,
  prodigal, megahit; minimap2 is optional) can be found and fails if they
  cannot. ``--check-install --verbose`` prints where each tool was found.
* ``ngless --help`` now lists all supported command-line options.

For the complete list, see the ``ChangeLog``.

Version 1.6.0
-------------

*Released on August 4 2026*

Starting with version 1.6, **NGLess is based on a new implementation written in
Rust** (previous versions were written in Haskell). See `Rust implementation
<rust.html>`__ for the full story. Version 1.6 is intended as a compatible
replacement for 1.5: the same scripts should produce the same results.

Changes with respect to 1.5.0
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**Upgrading.** NGLess 1.6 supports a single language version. You must declare::

    ngless "1.6"

at the top of your scripts. Declaring ``ngless "1.5"`` (or any older version) is
now an **error** (earlier 1.6 pre-releases accepted ``1.5`` with a warning; that
is no longer the case). The built-in modules (``parallel``, ``samtools``,
``mocat``, …) now also track the ngless version: import them at version ``1.6``.
Older module versions are still accepted, with the latest behaviour, but print a
deprecation warning.

**Changed:**

* ``count()`` now reports an error when more than one annotation source is given
  (``features=['seqname']``, ``gff_file``, ``functional_map``, or
  ``reference``). Before, all but one were silently ignored.
* ``import "motus"`` and ``import "soap"`` (the obsolete built-in modules) are
  rejected with an error explaining what to use instead (for mOTUs, the
  `external module <motus3.html>`__ with ``local import``).
* A constant out-of-bounds index into a list (e.g., ``x[5]`` when ``x`` has 3
  elements) is now reported as soon as the list is assigned, rather than when
  the indexing is reached.
* The values of the ``{hash}`` auto-comment (also used for the ``parallel``
  module's lock directories) are different (they remain deterministic).

**Removed (previously deprecated):**

* The ``strand`` argument to ``count()`` — use ``sense`` (``{both}`` /
  ``{sense}`` / ``{antisense}``) instead; ``strand=True`` is ``sense={sense}``.
* The ``--search-dir`` command-line flag — use ``--search-path``.
* The (never-implemented) ``--check-deprecation`` flag.

**New and improved:**

* The HTML run report is now a single self-contained ``index.html`` that embeds
  its own data and makes no network requests, so it works offline on compute
  clusters (the 1.5 report loaded AngularJS/jQuery/Bootstrap/d3 from CDNs).
* Inline scripts (passed with ``-e``/``--script``) no longer write an HTML
  report directory by default. Previously every run produced a report; now the
  one-liner path skips it, since a throwaway command rarely wants a report
  directory left behind. Running a script from a file is unchanged. Pass
  ``--create-report`` (or an explicit ``-o``/``--html-report-directory``) to
  force a report for an inline script.
* ``write()`` and ``collect()`` support ``auto_comments=[{date}]``, which
  prepends a ``Script run on <date>`` line to the output.
* Added the ``{always_3_fq_files}`` format flag to ``write()``.
* Better suggestions for mistyped arguments/flags (matching by prefix, e.g.
  ``ref=`` for ``reference=``).
* ``write()`` now writes output files atomically (a failed run never leaves a
  half-written file), recompresses paired output concurrently under ``--jobs``,
  and sorts directly to BAM when a ``samtools_sort`` result feeds a BAM
  ``write()``.
* Functions that take an output file now check the output directory *before* the
  script runs, even when the file name is only computed at run time (e.g.
  ``ofile=OUTPUT_DIRECTORY </> sample.name() + '.fna.gz'``). Previously, a
  missing output directory was only reported once the write was reached, i.e.
  after mapping or assembly had already run.
* When an ``import`` of a local module cannot be found, the error lists every
  location that was searched (and, if other versions of the module are
  available, lists those too). Under ``--trace``, each candidate is printed as
  it is checked.

For the complete list, see the ``ChangeLog``.

Changes with respect to the 1.6.0 pre-releases
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If you were testing the ``1.6.0-beta1`` or ``1.6.0-beta2`` pre-releases, note
that the final release fixes several features that the pre-releases had not
fully ported from 1.5:

* The ``encoding`` argument to ``fastq()``/``paired()`` (and, through them,
  ``load_fastq_directory()``/``load_mocat_sample()``) is honoured again; the
  betas accepted it but always auto-detected the quality encoding.
* External modules can declare ``references:`` again, so catalog modules such as
  ``igc``, ``om-rgc``, and the gut-catalog modules resolve their bundled
  references in ``map()`` and ``count()``.
* The distinction between global and local module imports is restored: a plain
  ``import`` is again only accepted for known modules (which are auto-downloaded
  if not present locally), while a local-only module requires ``local import``.
* External module commands see ``NGLESS_NR_CORES`` set to the configured worker
  thread count instead of a hard-coded 1.
* Fixed a deadlock where ``map()`` could hang forever on samples where ``bwa
  mem`` writes a large amount of output to stderr.

Relative to beta1 specifically, beta2 had already made ``ngless "1.6"`` the only
accepted language version (beta1 accepted ``"1.5"`` with a warning), removed the
deprecated ``count()`` ``strand`` argument, the ``--search-dir`` flag and the
unimplemented ``--check-deprecation`` flag, and restored transparent ``.xz``
support, the HTML run report, parallel-module progress reporting,
``format={sam|bam}`` on ``write()``, ``preprocess(keep_singles=False)`` and
reference-based ``count()``. The internal output hash
(``auto_comments=[{hash}]`` and the parallel lock/stats directory names) also
changed its values between beta1 and beta2; it remains deterministic and
content-addressed.


Version 1.5.0
-------------

*Released on September 14 2022*

The two big changes are:

1. the ability to use `Yaml <yaml-list.html>`__ files to specify samples,
2. the introduction of ``run_for_all`` (and ``run_for_all_samples``) functions to simplify the usage of the ``parallel`` module (see `standard library docs <stdlib.html>`__).

Several of the other changes were then to support these two features.
Additionally, some minor fixes and improvements were made.

User-visible Improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Add ``load_sample_list`` function to load samples in YAML format (see `YAML Samples <yaml-list.html>`_).
- Add ``compress_level`` argument to ``write`` function to specify the compression level.
- Added ``name()`` method to ``ReadSet`` objects, so you can do::

    input = load_fastq_directory("my-sample")
    print(input.name())

which will print ``my-sample``.
- Added ``println`` function which works like ``print`` but prints a newline after the output.
- Make ``print()`` accept ints and doubles as well as strings.
- Added ``run_for_all`` function to ``parallel`` module, simplifying its `API <stdlib.html>`__.
- When using the ``parallel`` module and a job fails, writes the log to the corresponding ``.failed`` file.
- External modules can now use the ``sequenceset`` type to represent a FASTA file.
- The ``load_fastq_directory`` function now supports ``.xz`` compressed files.
- The ``parallel`` module now checks for stale locks **before** re-trying failed tasks. The former model could lead to a situation where a particular sample failed deterministically and then blocked progress even when some locks were stale.

Bugfixes
~~~~~~~~

- The ``parallel`` module should generate a ``.failed`` file for each failed job, but this was not happening in every case.
- Fixed parsing of GFF files to support negative values (reported by Josh Sekela on the `mailing-list <https://groups.google.com/g/ngless/c/kf6y2MWBfec/m/2DicyAH3DwAJ>`__).


Version 1.4.2
-------------

Released *21 July 2022*

Bugfixes
~~~~~~~~

- Fix bug with parsing GFF files (it was assumed that _scores_ were always positive)


Version 1.4.1
-------------

Released *3 June 2022*

Bugfixes
~~~~~~~~

- Fix bug with *low memory mode*

Version 1.4.0
-------------

Released *30 May 2022*

User-visible Improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- ``write()`` now returns the filename used
- ``write()`` can use multiple threads
- Better error messages in multiple situations
- Add a module for `GMGC — Global Microbial Gene Catalogue <https://www.nature.com/articles/s41586-021-04233-4>`__
- Old ``motus`` (version 1) module deprecated

Bugfixes
~~~~~~~~

- Update `--install-reference-data` mode to newer URLs, see `#107 <https://github.com/ngless-toolkit/ngless/issues/107>`__
- Update `--create-reference-pack` mode to newer format (where indices are
  versioned), see `#108 <https://github.com/ngless-toolkit/ngless/issues/108>`__
- Do not fail when merging empty files (`#113 <https://github.com/ngless-toolkit/ngless/issues/113>`__)


Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- Better building infrastructure
- Switched to the tasty testing framework
- ``assemble()`` is now using a more up to date version of megahit, which means
  that the older versions cannot be run.


Version 1.3.0
-------------

Released *28 January 2021*

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Adds conversion from string to numbers (int or double) and back
- Better error message if the user attempts to use the non-existent ``<\>``
  operator (suggest ``</>``)
- Validate ``count()`` headers on ``--validate-only``

Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- Switched internal interval structure to `interval-int
  <https://github.com/ngless-toolkit/interval-to-int/>`__. For users using
  GFF-style annotation in ``count()``, this should result in a significant
  improvement (less memory, faster performance)
- Use zstd compression for more temporary files

Bugfixes
~~~~~~~~
- Fix cases where sample names contain ``/`` and ``collect()`` (`issue 141
  <https://github.com/ngless-toolkit/ngless/issues/141>`__)


Version 1.2.0
-------------

Released *12 July 2020*.

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Added function `load_fastq_directory <Functions.html#load_fastq_directory>`__
  to the builtin namespace. This was previously available under the ``mocat``
  module, but it had become much more flexible than the original MOCAT version,
  so it was no longer a descriptive name.
- Better messages in `parallel
  <https://ngless.readthedocs.io/en/latest/stdlib.html?highlight=lock1#parallel-module>`__
  module when there are no free locks.


Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- Modules can now specify their annotation as a URL that NGLess downloads on a
  "as needed" basis: in version 1.1, only FASTA files were supported.
- Memory consumption of `count() function <Functions.html#count>`__ has been
  improved when using GFF files (*ca.* ⅓ less memory used).
- This one is *hopefully **not** user-visible*: Previously, NGLess would ship
  the Javascript libraries it uses for the HTML viewer and copy them into all
  its outputs. Starting in v1.2.0, the HTML viewer links to the live versions
  online.

Version 1.1.1
-------------

This is a bugfix release and results should not change. In particular, a
sequence reinjection bug was fixed.

Version 1.1.0
-------------

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Added `discard_singles() function <Functions.html#discard-singles>`__.
- Added ``include_fragments`` option to `orf_find()
  <Functions.html#orf-find>`__.
- The `countfile <https://ngless.readthedocs.io/en/latest/Functions.html#countfile>`__ now
  reorders its input if it is not ordered. This is necessary for correct usage.
- More flexible loading of ``functional_map`` arguments in `count
  <https://ngless.readthedocs.io/en/latest/Functions.html#count>`__ to accept multiple comment
  lines at the top of the file as produced by `eggnog-mapper
  <https://eggnog-mapper.embl.de/>`__.
- Added ``sense`` argument to the `count
  <https://ngless.readthedocs.io/en/latest/Functions.html#count>`__ function, generalizing the
  previous ``strand`` argument (which is deprecated). Whereas before it was
  only possible to consider features either to be present on both strands or
  only on the strand to which they are annotated, now it is also possible to
  consider them present only on the opposite strand (which is necessary for
  some strand-specific protocols as they produce the opposite strand).
- Added ``interleaved`` argument to `fastq
  <https://ngless.readthedocs.io/en/latest/Functions.html#fastq>`__
- ``load_mocat_sample`` now checks for mismatched paired samples (`#120
  <https://github.com/ngless-toolkit/ngless/issues/120>`__) - Better messages
  when collect call could not finish (following discussion on the `mailing list
  <https://groups.google.com/forum/#!topic/ngless/jIEcC7LVJgI>`__)
- Modules can now specify their resources as a URL that NGLess downloads on a
  "as needed" basis.
- `len <https://ngless.readthedocs.io/en/latest/Functions.html#len>`__ now works on lists

Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- ZSTD compression is available for output and intermediate files use it for
  reduced temporary space usage (and possibly faster processing).
- Faster check for column headers in ``functional_map`` argument to `count()
  <https://ngless.readthedocs.io/en/latest/Functions.html#count>`__ function: now it is
  performed *as soon as possible* (including at the top of the script if the
  arguments are literal strings), thus NGLess can fail faster.
- ZSTD compression is available for output and intermediate files use it for
  reduced temporary space usage (and possibly faster processing).
- Faster check for column headers in ``functional_map`` argument to `count()
  <https://ngless.readthedocs.io/en/latest/Functions.html#count>`__ function: now it is
  performed *as soon as possible* (including at the top of the script if the
  arguments are literal strings), thus NGLess can fail faster.

Version 1.0.1
-------------

This is a bugfix release and results should not change.

Bugfixes
~~~~~~~~

- Fix bug with external modules and multiple fastQ inputs.
- Fix bug with resaving input files where the original file was sometimes
  moved (thus removing it).
- When ``bwa`` or ``samtools`` calls fail, show the user the stdout/stderr from
  these processes (see `#121
  <https://github.com/ngless-toolkit/ngless/issues/121>`__).

Version 1.0
-----------

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- The handling of multiple annotations in `count
  <https://ngless.readthedocs.io/en/latest/Functions.html#count>`__ (i.e., when the user
  requests multiple ``features`` and/or ``subfeatures``) has changed. The
  previous model caused a few issues (`#63
  <https://github.com/ngless-toolkit/ngless/issues/63>`__, but also mixing with
  `collect() <https://ngless.readthedocs.io/en/latest/Functions.html#collect>`__. Unfortunately,
  this means that scripts asking for the old behaviour in their version
  declaration are no longer supported if they use multiple features.

Version 0.11
------------

Released March 15 2019 (**0.11.0**) and March 21 2019 (**0.11.1**).

Version 0.11.0 used ZStdandard compression, which was not reliable (the
official haskell zstd wrapper has issues). Thus, it was removed in v0.11.1.
Using v0.11.0 is **not recommended**.

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Module samtools (version 0.1) now includes `samtools_view`
- Add `--verbose` flag to check-install mode (`ngless --check-install --verbose`)
- Add early checks for input files in more situations (`#33 <https://github.com/ngless-toolkit/ngless/issues/33>`__)
- Support compression in `collect()` output (`#42 <https://github.com/ngless-toolkit/ngless/issues/42>`__)
- Add `smoothtrim() <https://ngless.readthedocs.io/en/latest/Functions.html#smoothtrim>`__ function

Bugfixes
~~~~~~~~
- Fix bug with `orf_find` & `prots_out` argument
- Fix bug in garbage collection where intermediate files were often left on disk for far longer than necessary.
- Fix CIGAR (`#92 <https://github.com/ngless-toolkit/ngless/issues/92>`__) for select() blocks

Internal improvements
~~~~~~~~~~~~~~~~~~~~~
- Switched to diagrams package for plotting. This should make building easier as cairo was often a complicated dependency.
- Update to LTS-13 (GHC 8.6)
- Update minimap2 version to 2.14
- Call bwa/minimap2 with interleaved fastq files. This avoids calling it twice (which would mean that the indices were read twice).
- Avoid leaving open file descriptors after FastQ encoding detection
- Tar extraction uses much less memory now (`#77 <https://github.com/ngless-toolkit/ngless/issues/77>`__)


Version 0.10.0
--------------

Released Nov 12 2018

Bugfixes
~~~~~~~~
- Fixed bug where header was printed even when STDOUT was used
- Fix to lock1's return value when used with paths (`#68 - reopen <https://github.com/ngless-toolkit/ngless/issues/68>`__)
- Fixed bug where writing interleaved FastQ to STDOUT did not work as expected
- Fix saving fastq sets with --subsample (issue `#85 <https://github.com/ngless-toolkit/ngless/issues/85>`__)
- Fix (hypothetical) case where the two mate files have different FastQ encodings

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- samtools_sort() now accepts by={name} to sort by read name
- Add __extra_megahit_args to assemble() (`issue #86 <https://github.com/ngless-toolkit/ngless/issues/86>`__)
- arg1 in external modules is no longer always treated as a path
- Added expand_searchdir to external modules API (`issue #56 <https://github.com/ngless-toolkit/ngless/issues/56/>`__)
- Support _F/_R suffixes for forward/reverse in load_mocat_sample
- Better error messages when version is mis-specified
- Support `NO_COLOR <https://no-color.org/>`__ standard: when ``NO_COLOR`` is
  present in the environment, print no colours.
- Always check output file writability (`issue #91 <https://github.com/ngless-toolkit/ngless/issues/91>`__)
- ``paired()`` now accepts ``encoding`` argument (it was documented to, but mis-implemented)

Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- NGLess now pre-emptively garbage collects files when they are no longer
  needed (`issue #79 <https://github.com/ngless-toolkit/ngless/issues/79/>`__)

Version 0.9.1
-------------

Released July 17th 2018

- Added `NGLess preprint citation
  <https://www.biorxiv.org/content/early/2018/07/13/367755>`__

Version 0.9
-----------

Released July 12th 2018

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Added ``allbest()`` method to MappedRead.
- NGLess will issue a warning before overwriting an existing file.
- Output directory contains PNG files with basic QC stats
- Added modules for gut gene catalogs of `mouse <https://www.nature.com/articles/nbt.3353>`__, `pig <https://www.nature.com/articles/nmicrobiol2016161>`__, and `dog <https://microbiomejournal.biomedcentral.com/articles/10.1186/s40168-018-0450-3>`__
- Updated the `integrated gene catalog <https://www.nature.com/articles/nbt.2942>`__

Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- All lock files now are continuously "touched" (i.e., their modification time
  is updated every 10 minutes). This makes it easier to discover stale lock
  files.
- The automated downloading of builtin references now uses versioned URLs, so
  that, in the future, we can change them without breaking backwards
  compatibility.

Version 0.8.1
-------------

Released June 5th 2018

This is a minor release and upgrading is recommended.

Bugfixes
~~~~~~~~

- Fix for systems with non-working locale installations
- Much faster `collect <Functions.html#count>`__ calls
- Fixed `lock1
  <https://ngless.readthedocs.io/en/latest/stdlib.html?highlight=lock1#parallel-module>`__ when
  used with full paths (see `issue #68 <https://github.com/ngless-toolkit/ngless/issues/68>`__)
- Fix expansion of searchpath with external modules (see `issue #56
  <https://github.com/ngless-toolkit/ngless/issues/56>`__)

Version 0.8
-----------

Released May 6th 2018

Incompatible changes
~~~~~~~~~~~~~~~~~~~~

- Added an extra field to the FastQ statistics, with the fraction of basepairs
  that are not ATCG. This means that uses of `qcstats
  <Functions.hml#qcstats>`__ must use an up-to-date version declaration.

- In certain cases (see below), the output of count when using a GFF will change.

User-visible improvements
~~~~~~~~~~~~~~~~~~~~~~~~~

- Better handling of multiple features in a GFF. For example, using a GFF
  containing "gene_name=nameA,nameB" would result in::

      nameA,nameB    1

    Now the same results in::

      nameA          1
      nameB          1

  This follows after `https://git.io/vpagq <https://git.io/vpagq>`__ and the
  case of *Parent=AF2312,AB2812,abc-3*

- Support for `minimap2 <https://github.com/lh3/minimap2>`__ as alternative
  mapper. Import the ``minimap2`` module and specify the ``mapper`` when
  calling `map <Functions.html#map>`__. For example::

    ngless '0.8'
    import "minimap2" version "1.0"

    input = paired('sample.1.fq', 'sample.2.fq', singles='sample.singles.fq')
    mapped = map(input, fafile='ref.fna', mapper='minimap2')
    write(mapped, ofile='output.sam')

- Added the ``</>`` operator. This can be used to concatenate filepaths. ``p0
  </> p1`` is short for ``p0 + "/" + p1`` (except that it avoids double forward
  slashes).

- Fixed a bug in `select <Functions.html#select>`__ where in some edge cases,
  the sequence would be incorrectly omitted from the result. Given that this is
  a rare case, if a version prior to 0.8 is specified in the version header,
  the old behaviour is emulated.

- Added bzip2 support to `write <Functions.html#write>`__.

- Added reference argument to `count <Functions.html#count>`__.

Bug fixes
~~~~~~~~~

- Fix writing multiple compressed Fastq outputs.

- Fix corner case in `select <Functions.html#select>`__. Previously, it was
  possible that some sequences were wrongly removed from the output.

Internal improvements
~~~~~~~~~~~~~~~~~~~~~

- Faster `collect() <Functions.html#collect>`__
- Faster FastQ processing
- Updated to bwa 0.7.17
- External modules now call their init functions with a lock
- Updated library collection to LTS-11.7

Version 0.7.1
-------------

Released Mar 17 2018

Improves memory usage in ``count()`` and the use the ``when-true`` flag in
external modules.

Version 0.7
-----------

Released Mar 7 2018

New functionality in NGLess language
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


- Added `max_trim <methods.html>`__ argument to ``filter`` method of
  ``MappedReadSet``.
- Support saving compressed SAM files
- Support for saving interleaved FastQ files
- Compute number Basepairs in FastQ stats
- Add ``headers`` argument to `samfile function <Functions.html#samfile>`__

Bug fixes
~~~~~~~~~

- Fix ``count``'s mode ``{intersection_strict}`` to no longer behave as ``{union}``
- Fix ``as_reads()`` for single-end reads
- Fix ``select()`` corner case

In addition, this release also improves both speed and memory usage.


Version 0.6
-----------

Released Nov 29 2017

Behavioural changes
~~~~~~~~~~~~~~~~~~~


- Changed ``include_m1`` default in `count() <Functions.html#count>`__ function
  to True

New functionality in NGLess language
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

- Added `orf_find <Functions.html#orf_find>`__ function (implemented through
  Prodigal) for open reading frame (ORF) predition

- Add `qcstats() <Functions.html#qcstats>`__ function to retrieve the computed
  QC stats.

- Added reference alias for a more human readable name
- Updated builtin referenced to include latest releases of assemblies

New functionality in NGLess tools
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

- Add --index-path functionality to define where to write indices.

- Allow `citations` as key in external modules (generally better citations
  information)

- Use multiple threads in SAM->BAM conversion

- Better error checking/script validation

Bug fixes
~~~~~~~~~

- Output preprocessed FQ statistics (had been erroneously removed)
- Fix --strict-threads command-line option spelling
- Version embedded megahit binary
- Fixed inconsistency between reference identifiers and underlying files



Version 0.5.1
-------------

Released Nov 2 2017

Fixed some build issues

Version 0.5
-----------

Released Nov 1 2017

First release supporting all basic functionality.
