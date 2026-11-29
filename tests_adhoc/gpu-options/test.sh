#!/bin/sh

set -eu

tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT
cd "$tmpdir"
echo 'def main (xs: []i32) = map (+1) xs' > map.fut

# The generated OpenCL executable shares its launch options with CUDA and HIP.
# --help parses the preceding options without initialising a device.
futhark opencl map.fut
./map --default-thread-block-size=32 --default-num-thread-blocks=2 --help >/dev/null 2>&1
./map --default-group-size=32 --default-num-groups=2 --help >/dev/null 2>&1

# PyOpenCL generates its own argument parser.
futhark pyopencl -o pymap map.fut
python3 pymap --help > options.txt
grep -q -- '--default-thread-block-size' options.txt
grep -q -- '--default-num-thread-blocks' options.txt
