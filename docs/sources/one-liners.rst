=================
NGLess one liners
=================

``ngless`` can be used as a traditional command line transformer utility, using
the ``-e`` argument to pass an inline script on the command line.

The ``-p`` (or ``--print-last``) argument tells ngless to output the value of
the last expression to *stdout*. Progress messages go to *stderr*, so the output
can be redirected or piped. Add ``-q`` (``--quiet``) to silence them.

When a script is passed inline with ``-e``, ngless does **not** write an HTML
report directory by default (unlike when running a script from a file). Pass
``--create-report`` (or ``-o``/``--html-report-directory``) to produce one
anyway.

The version declaration (``ngless "1.7"``) is optional in an inline script,
*unless* the script imports a module (see `Mapping reads to a FASTA file`_
below). An inline script can span several lines: just keep the newlines inside
the quotes.

All the file names below (``file.sam``, ``reads.fq.gz``, ...) are placeholders
for your own files.

Converting a SAM/BAM file to a FASTQ file
-----------------------------------------

::

    $ ngless -pe 'as_reads(samfile("file.sam"))' > file.fq

BAM files work the same way (the format is determined from the file name), as
do compressed SAM files (``file.sam.gz``, ...).

This is equivalent to the full script::

    ngless "1.7" # <- version declaration, optional on the command line
    samcontents = samfile("file.sam") # <- load a SAM/BAM file
    reads = as_reads(samcontents) # <- just get the reads (w quality scores)
    write(reads, ofile=STDOUT) # <- write them to STDOUT (default format: FASTQ)

This only works if the data in the SAM file is single-end, as ``-p`` outputs a
single FastQ stream. For paired-end data, write to a file instead::

    $ ngless -e 'write(as_reads(samfile("file.sam")), ofile="output.fq")'

which will write 3 files: ``output.pair.1.fq``, ``output.pair.2.fq``, and
``output.singles.fq`` (the first two for the paired-end reads and the last one
for reads without a mate). Alternatively, you can output a single *interleaved*
FastQ stream (each read followed by its mate, then the reads without a mate)::

    $ ngless -e 'write(as_reads(samfile("file.sam")), ofile=STDOUT, format_flags={interleaved})' > file.fq

Getting the mapped (or unmapped) reads from a SAM/BAM file
----------------------------------------------------------

Building on the previous example. We can add a ``select()`` call to only output
mapped reads::

    $ ngless -pe 'as_reads(select(samfile("file.bam"), keep_if=[{mapped}]))' > mapped.fq

This is equivalent to the full script::

    ngless "1.7" # <- version declaration, optional on the command line
    samcontents = samfile("file.bam") # <- load a SAM/BAM file
    samcontents = select(samcontents, keep_if=[{mapped}]) # <- select only *mapped* reads
    reads = as_reads(samcontents) # <- just get the reads (w quality scores)
    write(reads, ofile=STDOUT) # <- write them to STDOUT (default format: FASTQ)

Conversely, ``keep_if=[{unmapped}]`` outputs the reads that did *not* map. For
example, if ``host.bam`` contains reads mapped against a host genome, this gets
the reads that do not come from the host::

    $ ngless -pe 'as_reads(select(samfile("host.bam"), keep_if=[{unmapped}]))' > non-host.fq

Converting and filtering SAM/BAM files
--------------------------------------

The output format is determined from the file name, so converting a SAM file to
BAM is just::

    $ ngless -e 'write(samfile("file.sam"), ofile="file.bam")'

Keeping only the reads that map to a single location::

    $ ngless -e 'write(select(samfile("file.bam"), keep_if=[{mapped}, {unique}]), ofile="unique.bam")'

Mapping statistics
------------------

``mapstats`` counts the reads (both mates of a pair count as one), how many
of them mapped, and how many mapped to a single location::

    $ ngless -qpe 'mapstats(samfile("file.bam", name="sample"))'
            sample
    total   2772
    aligned 1310
    unique  1299

The ``name`` argument sets the column header (without it, the file name is
used).

Reading from STDIN
------------------

For a true Unix-like utility, the input should be read from standard input.
This can be achieved with the special file ``STDIN``, so that ngless can be
used as part of a pipeline. For example, to compute mapping statistics
directly from the output of a mapper::

    $ minimap2 -a ref.fa reads.fq | ngless -qpe 'mapstats(samfile(STDIN, name="sample"))'

or to extract the mapped reads::

    $ minimap2 -a ref.fa reads.fq | ngless -pe 'as_reads(select(samfile(STDIN), keep_if=[{mapped}]))' > mapped.fq

Counting reads per reference sequence
-------------------------------------

``count`` with ``features=["seqname"]`` counts how many reads mapped to each
reference sequence (for example, to each contig or chromosome)::

    $ ngless -qpe 'count(samfile("file.bam", name="sample"), features=["seqname"], multiple={all1})'
            sample
    -1      1462
    I       278
    II      215
    ...

The ``-1`` row holds the reads that could not be assigned (here, the unmapped
reads); pass ``include_minus1=False`` to omit it. ``multiple={all1}`` counts a
read that maps to several sequences once for each of them; the default
(``{dist1}``) distributes such reads in proportion to the uniquely mapped
reads, which gives fractional counts. To save the table as a CSV file, use
``write`` (counts are written as TSV unless ``format={csv}`` is given)::

    $ ngless -e 'write(count(samfile("file.bam"), features=["seqname"], multiple={all1}), ofile="counts.csv", format={csv})'

Converting between compression formats
--------------------------------------

NGLess reads and writes gzip, bzip2, xz, and zstd compressed files
transparently (based on the file extension). For example, to recompress a FastQ
file with zstd::

    $ ngless -e 'write(fastq("reads.fq.bz2"), ofile="reads.fq.zst")'

Checking that a FastQ file is valid
-----------------------------------

Loading a FastQ file reads it all to compute the quality statistics, so this
one-liner reports an error (and exits with a non-zero status) if the file is
truncated or malformed::

    $ ngless -qe 'fastq("reads.fq.gz")' && echo OK

On a broken file, the error names the problem and the record, for example::

    Data Error (the input data did not conform to NGLess' expectations)
    In FastQ file 'reads.fq': Length of quality line is not the same as sequence (in FastQ record "@r1")

Quality trimming a FastQ file
-----------------------------

An inline script can have several lines, which is convenient for
``preprocess`` blocks::

    $ ngless -pe 'input = fastq("reads.fq.gz")
    preprocess(input) using |read|:
        read = substrim(read, min_quality=25)
        if len(read) < 45:
            discard' > trimmed.fq

See `Preprocessing <preprocess.html>`__ for the other operations that can be
used inside the block.

Mapping reads to a FASTA file
-----------------------------

``map`` builds the index for the FASTA file the first time that it is used.
By default, NGLess uses bwa::

    $ ngless -e 'write(map(fastq("reads.fq.gz"), fafile="ref.fa"), ofile="mapped.bam")'

To use minimap2 instead, the script must import the ``minimap2`` module. A
script that imports a module must start with the version declaration::

    $ ngless -e 'ngless "1.7"
    import "minimap2" version "1.7"
    write(map(fastq("reads.fq.gz"), fafile="ref.fa", mapper="minimap2"), ofile="mapped.bam")'

Sorting a BAM file
------------------

Similarly, using the `samtools module <stdlib.html#samtools-module>`__::

    $ ngless -e 'ngless "1.7"
    import "samtools" version "1.7"
    write(samtools_sort(samfile("file.bam")), ofile="sorted.bam")'
