.. _futhark-profile(1):

===============
futhark-profile
===============

SYNOPSIS
========

futhark profile JSONFILES

DESCRIPTION
===========

This tool produces human- and browser-readable profiling information based on
information collected with :ref:`futhark bench<futhark-bench(1)>`.
Futhark has basic support for profiling.
The system can collect information about the run-time behaviour
of the program, and connects it as best it is able to the program source code.
This works best for the GPU backends, and not at all for the sequential
backends. The collected information can then be used to estimate the source of
inefficiencies.

USAGE
=====

The first step is to run :ref:`futhark bench<futhark-bench(1)>` on
your program, while passing ``--profile`` and ``--json``. This will
produce a JSON file containing runtime measurements, as well as
collected profiling information. If you neglect to pass ``--profile``,
the profiling information will be missing. The information in the JSON
file is complete, but it is difficult for humans to read.

The next step is to run ``futhark profile`` on the JSON file. For a JSON file
``prog.json``, this will create a *top level directory* ``prog.prof`` that
contains files with human-readable profiling information. A set of files will be
created for each benchmark dataset, in a subdirectory for each program and
entry point. The dataset HTML reports include the log and timeline even when
the source files are unavailable. If the source files passed to ``futhark
bench`` are accessible via the original paths, the reports also link to HTML
files with annotated source code.

Open ``prog.prof/index.html`` to browse the program indexes. Each program
index links to the dataset indexes that were generated successfully.
Failed datasets and datasets with neither a log nor profiling information do
not have an HTML index.

You can pass multiple JSON files to ``futhark profile``. Each will
produce a distinct top level directory.

Files produced
--------------

Supposing a dataset ``foo`` for an entry point in ``source-file.fut``.
``futhark profile`` will produce the following files and directories in the
subdirectory for the program.

* ``foo.log``: the running log produced during execution. Contains many details
  on dynamic behaviour, depending on the exact backend.

* ``foo.summary``: a summary of memory usage and cost centres. For the GPU
  backends, the cost centres are kernel executions and memory copies.

* ``foo.timeline``: a list of all recorded profiling events, in the order in
  which they occurred, along with their runtime and other available information,
  most importantly the source locations.

* ``foo-index.html``: overview file and guide to the other html files.
  Contains the log and timeline as preformatted text, with links to jump to
  either section, and navigation to the source and cost centre pages.
  This is the entry file for profile exploration. Missing logs or profiling
  information are indicated explicitly; a recorded empty log or timeline is
  shown as empty. A dataset with only a log still gets an HTML report. Failed
  datasets and datasets with neither a log nor a profile do not.

The HTML sections contain the same text as the log and timeline files, which
remain available separately. Event order, durations, and provenance are
preserved; backend-specific event details remain in the input JSON. No
allocation/deallocation events or start times are inferred from the log.

The log file is often too verbose to be useful, but the summary and timeline
should be inspected, even if the latter is sometimes fairly large.

All the other files require a web browser but may provide easier access
to the timing data, since the source resolution and parsing is done already.

Technicalities
--------------

The profiling information, including the log, is collected from a
*final* run performed after all the measured runs.  Profiling
information is not collected during the runs that contribute to the
runtime measurement reported by ``futhark bench``.  However, enabling
profiling may still affect performance, as it changes the
behaviour of the run time system.

Raw reports
-----------

Alternatively, the JSON file passed to ``futhark profile`` may also be a raw
profiling report as produced by the C API function ``futhark_context_report()``.
A directory is still created, but it will only contain a single set of files,
and it will not contain a log. Open ``index.html`` in this directory to read
the timeline and browse the source information. The text files are named
``summary`` and ``timeline``.

EXAMPLES
========

This shows the sequence of commands one might use to profile the
program ``LocVolCalib.fut``, which has three datasets associated with
it, using the ``hip`` backend::

 $ futhark bench --backend=hip --profile --json result.json LocVolCalib.fut
 $ futhark profile result.json
 $ tree result.prof/
 result.prof/
 ├── index.html
 └── program
     ├── data_large.in.html
     │   ├── 8e0a249a832c82adf2d6b639d9d05c29-LocVolCalib.fut.html
     │   ├── cost-centres.html
     │   └── style.css
     ├── data_large.in-index.html
     ├── data_large.in.log
     ├── data_large.in.summary
     ├── data_large.in.timeline
     ├── data_medium.in.html
     │   ├── 8e0a249a832c82adf2d6b639d9d05c29-LocVolCalib.fut.html
     │   ├── cost-centres.html
     │   └── style.css
     ├── data_medium.in-index.html
     ├── data_medium.in.log
     ├── data_medium.in.summary
     ├── data_medium.in.timeline
     ├── data_small.in.html
     │   ├── 8e0a249a832c82adf2d6b639d9d05c29-LocVolCalib.fut.html
     │   ├── cost-centres.html
     │   └── style.css
     ├── data_small.in-index.html
     ├── data_small.in.log
     ├── data_small.in.summary
     ├── data_small.in.timeline
     └── index.html

BUGS
====

Only the C-based backends currently support profiling.

The ``c`` backend does not actually record useful profiling information.

SEE ALSO
========

:ref:`futhark-bench(1)`
