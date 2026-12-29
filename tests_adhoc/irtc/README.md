# IR Type Checking

This directory contains tests for the IR type checker. We do not have nice
tooling for this; only a shell script. Each `.fut_soacs`/`.fut_gpu`/etc file is
passed to `futhark dev`, and the error message compared with the contents of the
corresponding `.expected` file. Only negative tests are currently supported.
Positive testing occurs implicitly through the normal integration tests.
