# Standard library

## Parallel module

This module allows you to run several parallel computations.

**Important**: when you use this module, you will often need to _run the NGLess
command multiple times_ (one for each sample). These can be run in parallel
(and even on different compute nodes on an HPC cluster).

### `run_for_all` interface

We will use two functions: `run_for_all` and `collect`.

`run_for_all :: [string] -> string` takes a list of strings and returns a
single element. It uses the filesystem to obtain a lock file so that if
multiple processes are running at once, each one will return a different
element. NGLess also marks results as *finished* once you have run a script to
completion.

The intended usage is that you simply run as many processes as inputs that you
have and ngless will figure everything out.

For example

    ngless "1.6"
    import "parallel" version "1.6"

    samples = ['Sample1', 'Sample2', 'Sample3']
    current = run_for_all(samples)

Now, when you run this script, `current` will be assigned to one of
`'Sample1'`, `'Sample2'`, or `'Sample3'`. You can use this to find your input
data:

    input = paired("data/" + current + ".1.fq.gz", "data/" + current + ".2.fq.gz")

Often, it's a good idea to combine `run_for_all` with `readlines` (a function which
returns the contents of all the non-empty lines in a file as a list of
strings):

    current = run_for_all(readlines('samples.txt'))
    input = paired("data/" + current + ".1.fq.gz", "data/" + current + ".2.fq.gz")

You now use `input` as in any other ngless script:

    mapped = map(input, reference='hg19')
    write(mapped, ofile='outputs/'+current+ '.bam')
    counts = count(mapped)
    write(counts, ofile='outputs/'+current+ '.txt')

This will result in both BAM files and counts being written to the `outputs/`
directory. The module also adds the `collect` function which can paste all the
counts together into a single table, for convenience:

    collect(
        counts,
        ofile='outputs/counts.txt.gz')

Now, only when all the samples have been processed, does NGLess collect all the
results into a single table.

`run_for_all` accepts an optional `tag` argument (a string), which is prepended to the names of the directories used for the lock
files and partial results. Use it when the same script runs over different
inputs that should not share locks (for example, when the sample list is
given through `ARGV`):

    current = run_for_all(readlines(ARGV[1]), tag=ARGV[1])

Alternatively, `set_parallel_tag(tag)` sets the tag for all the subsequent
`lock1()` and `collect()` calls in the script.

#### Running for all samples in a YAML file

`run_for_all_samples :: [readset] -> readset` works like `run_for_all`, but
takes a list of samples (such as the result of `load_sample_list`; see [YAML
sample lists](yaml-list.md)) and returns one of them:

    ngless "1.6"
    import "parallel" version "1.6"
    input = run_for_all_samples(load_sample_list('samples.yaml'))

The sample name (`input.name()`) is used for the lock files.

### `lock1` interface

Instead of `run_for_all`, you can use `lock1` which is more flexible, but also
potentially more complex.

`lock1 :: [string] -> string` takes a list of strings and returns a single
element. It has the exact same locking mechanism as `run_for_all` and using it
is very similar:

    ngless "1.6"
    import "parallel" version "1.6"

    samples = ['Sample1', 'Sample2', 'Sample3']
    current = lock1(samples)


The main difference is that with `lock1`, if you also use the `collect`
function, you need to explicitly pass the arguments `current` and `allneeded`
to `collect`:

    collect(
        counts,
        current=current,
        allneeded=samples,
        ofile='outputs/counts.txt.gz')

Now, only when all the samples in the `allneeded` argument have been processed,
does NGLess collect all the results into a single table.

The advantage of `lock1` over `run_for_all` is that you can have _multiple_
`lock1()` calls in the same script (only one `run_for_all` is accepted and
applies to the whole script).

#### Full "parallel" example

    ngless "1.6"
    import "parallel" version "1.6"

    sample = lock1(readlines('input.txt'))
    input = fastq(sample)
    mapped = map(input, reference='hg19')
    collect(count(mapped, features=['seqname']),
        current=sample,
        allneeded=readlines('input.txt'),
        ofile='output.tsv')

Now, you can run multiple `ngless` jobs in parallel and each will work on a
different line of `input.txt`.

### Parallel internals

Normally this should be invisible to you, but if you are curious or want to
debug an issue, here are the gory details:

The function `lock1()` will create a lock file in a sub-directory of
`ngless-locks`. This directory will be named by the hash value of the script.
Thus, any change to the script will force all data to be recomputed. This can
lead to over-computation but it ensures that you will always have the most up
to date results (ngless' first priority is correctness, performance is
important, but not at the risk of correctness). Note that the hash is computed
from the script, not from the input data: if you replace an input file while
keeping the script unchanged, samples that have already finished are not
recomputed (delete the `ngless-locks` directory to force this). Similarly, `collect()` will use
hashed values which encode both the script and the position within the script
(so that if you have more than one `collect()` call, they will not clash).

Within these directories, each entry has its own files, named after the entry
with any `/` or `\` replaced by `_`. Therefore, a list in which two entries
would get the same name (for example, `a/b` and `a_b`), or in which an entry is
repeated, is an error.

Lock files have their modification times updated once every 10 minutes while
NGLess is running. This allows the programme to easily identify stale files.
The software is very conservative, but any lock file with a modification time
older than one hour is considered stale and removed. Because NGLess writes
each output file atomically (to a temporary file, which is then renamed), the
main consequence of mis-identifying a stale lock (for example, you had a
compute node which lost network connectivity, but it comes back online after
an hour and resumes processing) is that extra computation is wasted: you will
not see a partially written file. Note that this guarantee applies to each
file individually: outputs that consist of several files (such as the two files
of paired-end reads) are written one file at a time.

## Batch module

    import "batch" version "1.6"

This module helps with running NGLess as part of an array job on an HPC
cluster. Importing it has two effects:

1. It defines two constants describing the index of the current job in the
   array (taken from `LSB_JOBINDEX` on LSF or `SGE_TASK_ID` on SGE/UGE):

   - `JOBINDEX_OR_0` (integer): the job index, or 0 when not running as an
     array job;
   - `JOBINDEX_VALID` (boolean): whether a job index was found.

2. If the scheduler advertises how many CPUs the job was allocated (through
   `OMP_NUM_THREADS`, `NSLOTS`, `LSB_DJOB_NUMPROC`, or `SLURM_CPUS_PER_TASK`,
   checked in this order), NGLess uses that many threads, overriding the `-j`
   command line option.

For example:

    ngless "1.6"
    import "batch" version "1.6"

    samples = readlines('samples.txt')
    if not JOBINDEX_VALID:
        println('This script must be run as an array job')
    ...

## Samtools module

This module exposes two samtools functionalities: sorting (`samtools_sort`) and
selecting reads in regions of interest (`samtools_view`).

    ngless '1.6'
    import "samtools" version "1.6"
    input = samfile('input.bam')
    sam_regions = samtools_view(input, bed_file="interesting_regions.bed")
    write(sam_regions, ofile='interesting.sam')

`samtools_view :: mappedreadset -> mappedreadset` returns a subset of the
mapped reads that overlap with the regions specified in the BED file.

    ngless '1.6'
    import "samtools" version "1.6"
    to_sort = samfile('input.bam')
    sorted = samtools_sort(to_sort)
    name_sorted = samtools_sort(to_sort, by={name})
    write(sorted, ofile='input.sorted.bam')
    write(name_sorted, ofile='input.name_sorted.bam')

`samtools_sort :: mappedreadset -> mappedreadset` returns a sorted version of
the dataset.

Internally, both functions call the samtools executable resolved by NGLess while respecting
your settings for the use of threads and temporary disk space. When combined
with other functionality, ngless can also often stream data into/from samtools
instead of relying on intermediate files (these optimizations should not change
the visible behaviour, only make the computation faster).

## Mocat module

    import "mocat" version "1.6"

This is a [MOCAT](http://vm-lux.embl.de/~kultima/MOCAT) compatibility layer to
make it easier to adapt projects from MOCAT to ngless.

### Functions

`load_mocat_sample :: string -> readset` this is now available as
`load_fastq_directory`.

Example usage:

    ngless "1.6"
    import "mocat" version "1.6"

    sample = load_mocat_sample('Sample1')
    mapped = map(sample, fafile='data/catalog.padded.fna')
    write(count(mapped, features=['seqname']), ofile='counts.txt')

This module can be combined with the parallel module (see above) to obtain a
very smooth upgrade from MOCAT to ngless.

