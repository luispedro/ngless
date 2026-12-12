# Command line options

Running `ngless --help` will show you all the command line options. Here we
describe the most important ones.

Many of the command line options can also be set in a configuration file
(`~/.config/ngless.conf` by default), but you can pass one explicitly:

   --config-file ARG        Configuration files to parse

The [configuraton](configuration.rst) section of the manual has more
information on which options can be set in the configuration file. Whenever an
option is set both in the config file and on the command line, then the command
line will take priority.

Note that, like configuration files, _command line options **do not change the
results**_. Any change in the results results from changing the NGLess script.
Command line options change _how_ the results are computed, not what they
should be.

## Using multiple threads

The main option is called `-j` and sets the number of threads.

   -j,--jobs,--threads ARG  Nr of threads to use

Use `-j auto` to use all the CPUs available to the process. The number of
threads cannot be set in the configuration file.

Using `--strict-threads/--no-strict-threads` controls whether this is a strict
or soft upper limit.

   --strict-threads         strictly respect the --threads option (by default,
                            NGLess will, occasionally, use more threads than
                            specified)
   --no-strict-threads      opposite of --strict-threads


## Paths

NGLess can generate large temporary files. By default it uses the system's
temporary directory, but it is often a good idea to set it to a path with a lot
of free disk space:

    -t,--temporary-directory ARG
                             Directory where to store temporary files
    
    
    --search-path ARG        Reference search directories (replace <references> in
                             script)
    --index-path ARG         Index path (directory where indices are stored)


## Debugging

A few options are useful for debugging:

    -n,--validate-only       Only validate input, do not run script
    --subsample              Subsample mode: quickly test a pipeline by discarding
                             90% of the input (see Advanced options)
    --trace                  Set highest verbosity mode
    --no-trace               opposite of --trace
    --keep-temporary-files   Whether to keep temporary files (default is delete
                             them)
    --no-keep-temporary-files
                             opposite of --keep-temporary-files


## Output

    -q,--quiet               Suppress informational output (and the header)
    -v,--verbosity ARG       Verbosity level (quiet|normal|full)
    --no-header              Do not print the run header

By default, NGLess starts a run by printing a header to standard output: the
version and the references to cite for the script. `--no-header` (or the
`print-header` configuration option) hides it. Quiet verbosity (`-q` or `-v
quiet`) hides the header as well as the informational messages printed to
standard error; warnings and errors are still shown. The header is also not
printed when the script itself writes to standard output.

## QC Reporting

   --create-report          create the report directory
   --no-create-report       opposite of --create-report
   -o,--html-report-directory ARG
                            name of output directory

By default, ngless writes an HTML report directory at the end of a run. The one
exception is inline scripts (passed with `-e`/`--script`): these do **not**
produce a report by default, as they are typically used for quick one-liners
where a report directory is unwanted. Pass `--create-report` (or an explicit
`-o`/`--html-report-directory`) to force a report even for an inline script.

