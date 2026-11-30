#!/bin/sh

set -eu

tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT
cd "$tmpdir"
echo 'def main (xs: []i32) = map (+1) xs' > map.fut

# The generated OpenCL executable shares its launch options with CUDA and HIP.
# --help parses the preceding options without initialising a device.
futhark opencl map.fut
./map --default-thread-block-size=32 --default-grid-size=2 --help > c-options.txt 2>&1

# PyOpenCL generates its own argument parser.
futhark pyopencl -o pymap map.fut
python3 pymap --help > py-options.txt
grep -q -- '--default-thread-block-size' py-options.txt
grep -q -- '--default-grid-size' py-options.txt

if grep -Eq -- '--default-(group-size|num-groups|num-thread-blocks)' c-options.txt py-options.txt; then
    echo "Unexpected legacy launch option in help" >&2
    exit 1
fi
