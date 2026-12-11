=======================================
Ocean Metagenomics Functional Profiling
=======================================

.. note::
    If you are starting out with NGLess for metagenomics profiling, consider
    using the predefined pipeline collection, `NG-meta-profiler
    <ng-meta-profiler.html>`__. This tutorial is based on deconstructing a
    pipeline very similar to those.


In this tutorial, we will analyse a small dataset of oceanic microbial
metagenomes.

.. note::
    This tutorial uses the full Ocean Microbial Reference Gene Catalog
    presented in `Structure and function of the global ocean microbiome
    <https://science.sciencemag.org/content/348/6237/1261359.long>`__ Sunagawa,
    Coelho, Chaffron, et al., Science, 2015

    This catalog contains ca. 40 million genes and requires **56GiB** of RAM


1. Download the toy dataset

First download all the tutorial data::

   ngless --download-demo ocean-short

This will `download
<https://ngless-resources.big-data-biology.org/Demos/ocean-short.tar.gz>`__ and
expand the data to a directory called ``ocean-short``.

This is a toy dataset. It is based on real data, but the samples were trimmed
so that they contains only 250k paired-end reads.

The dataset is organized in so that each directory contains a sample with
multiple fastq files). NGLess does not require this structure, but it is
convenient::

    $ cd ocean-short
    $ find
    ./SAMEA2621229.sampled
    ./SAMEA2621229.sampled/ERR594355_2.fastq.gz.short.fq.gz
    ./SAMEA2621229.sampled/ERR594355_1.fastq.gz.short.fq.gz
    ./SAMEA2621155.sampled
    ./SAMEA2621155.sampled/ERR599133_1.fastq.gz.short.fq.gz
    ./SAMEA2621155.sampled/ERR599133_2.fastq.gz.short.fq.gz
    ./SAMEA2621033.sampled
    ./SAMEA2621033.sampled/ERR594391_2.fastq.gz.short.fq.gz
    ./SAMEA2621033.sampled/ERR594391_1.fastq.gz.short.fq.gz
    ./tara.demo.sampled
    ./ocean-demo.ngl

.. note::
    The demo data also includes a script (``ocean-demo.ngl``), but it was
    written for an older version of NGLess and does not run with the current
    version. Use the script in this tutorial instead (the `full script`_ is at
    the end).

.. warning::
    The read files in the demo data are named in a way (``ERR594355_1.fastq.gz.short.fq.gz``)
    that ``load_fastq_directory`` does not recognise as paired-end, so they
    would be loaded as single-end reads. Before running the script, rename
    them (from inside the ``ocean-short`` directory)::

        for f in */*.fastq.gz.short.fq.gz; do mv "$f" "${f%.fastq.gz.short.fq.gz}.fq.gz"; done

The rest of this tutorial is an explanation of the steps in this script.

2. Preliminary imports

To run ngless, we need write a script. We start with a few imports::

    ngless "1.6"
    import "parallel" version "1.6"
    import "om-rgc" version "1.0"

These will all be used in the tutorial.

3. Parallelization

We are going to process each sample separately. For this, we use the ``lock1``
function from the `parallel <stdlib.html#parallel-module>`__ module (which we
imported before)::

    samples = readlines('tara.demo.sampled')
    sample = lock1(samples)

The ``readlines`` function reads a file and returns all lines. In this case, we
are reading the ``tara.demo.sampled`` file, which contains the three samples
(``SAMEA2621229.sampled``, ``SAMEA2621155.sampled``, and
``SAMEA2621033.sampled``).

``lock1()`` is a slightly more complex function. It takes a list and *locks one
of the elements* and returns it. It always chooses an element which has not
been locked before, so you each time you run _ngless_, you will get a different
sample.


4. Preprocessing

First, we load the data (the FastQ files)::

    input = load_fastq_directory(sample)

And, now, we preprocess the data::

    input = preprocess(input, keep_singles=False) using |read|:
        read = substrim(read, min_quality=25)
        if len(read) < 45:
            discard


5. Profiling using the OM-RGC

After preprocessing, we map the reads to the ocean microbial reference gene
catalog::

    mapped = map(input, reference='om-rgc', mode_all=True)

The line above is the reason we needed to import the ``om-rgc`` module: it made
the ``om-rgc`` reference available.

::

    mapped = select(mapped, keep_if=[{mapped}, {unique}])

Now, we need to ``count`` the results. This function takes the result of the
above and aggregates it different ways. In this case, we want to aggregate by
KEGG KOs, and eggNOG OGs::

    counts = count(mapped,
                features=['KEGG_ko', 'eggNOG_OG'],
                normalization={scaled})

6. Aggregate the results

We have done all this computation, now we need to save it somewhere. We will
use the ``collect()`` function to aggregate across all the samples processed::

    collect(counts,
            current=sample,
            allneeded=samples,
            ofile='omgc.profiles.txt')

7. Run it!

This is our script. We save it to a file (``process.ngl`` in this example) and
run it from the command line::

    $ ngless process.ngl

Note that we need a large amount (ca. 64GB) of RAM memory to be able to use the
OM-RGC. **You also need to run it once for each sample.** However, this can be
done in parallel, taking advantage of high performance computing clusters.


Full script
-----------

Here is the full script::

    ngless "1.6"
    import "parallel" version "1.6"
    import "om-rgc" version "1.0"


    samples = readlines('tara.demo.sampled')
    sample = lock1(samples)
    input = load_fastq_directory(sample)

    input = preprocess(input, keep_singles=False) using |read|:
        read = substrim(read, min_quality=25)
        if len(read) < 45:
            discard

    mapped = map(input, reference='om-rgc', mode_all=True)
    mapped = select(mapped, keep_if=[{mapped}, {unique}])
    collect(
            count(mapped,
                    features=['KEGG_ko', 'eggNOG_OG'],
                    normalization={scaled}),
            current=sample,
            allneeded=samples,
            ofile='omgc.profile.txt')


