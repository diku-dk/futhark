.. _futhark-autotune(1):

================
futhark-autotune
================

SYNOPSIS
========

futhark autotune [options...] <program.fut>

DESCRIPTION
===========

``futhark autotune`` attempts to find optimal values for threshold
parameters given representative datasets.  This is done by repeatedly
running the program through :ref:`futhark-bench(1)` with
different values for the threshold parameters.  When ``futhark
autotune`` finishes tuning a program ``foo.fut``, the results are
written to ``foo.fut.tuning``, which will then automatically be picked
up by subsequent uses of :ref:`futhark-bench(1)` and
:ref:`futhark-test(1)`.


OPTIONS
=======

--backend=BACKEND

  The backend used when compiling Futhark programs (without leading
  ``futhark``, e.g. just ``opencl``).  Defaults to ``opencl``.

--futhark=PROGRAM

  The program used to perform operations (eg. compilation).  Defaults
  to the binary running ``futhark autotune`` itself.

-h, --help

  Print help text to standard output and exit.

--pass-option=OPT

  Pass an option to programs that are being run.  For example, we
  might want to run OpenCL programs on a specific device::

    futhark autotune prog.fut --backend=opencl --pass-option=-dHawaii

-r RUNS, --runs=RUNS

  The number of runs per data set.  Defaults to 10.

--skip-compilation

  Do not run the compiler, and instead assume that the program has
  already been compiled.  Use with caution.

--spec-file=FILE

  Ignore the test specification in the program file(s), and instead
  load them from this other file.  These external test specifications
  use the same syntax as normal, but *without* line comment prefixes.
  A ``==`` is still expected.

--timeout=SECONDS

  Initial tuning timeout for each dataset in seconds. After running the initial
  tuning run on each dataset, the timeout is based on the run time of that
  initial tuning. Defaults to 600.

  A negative timeout means to wait indefinitely.

--tuning=EXTENSION

  Change the extension used for tuning files (``.tuning`` by default).

-v, --verbose

  Print verbose information about what the tuner is doing.  Pass
  multiple times to increase the amount of information printed.

-V, --version

  Print version information on standard output and exit.

SEE ALSO
========

:ref:`futhark-bench(1)`
