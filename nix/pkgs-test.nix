# Packages needed to test the compiler in CI, but not to build it.
{ pkgs, python }:
with pkgs;
[
  parallel

  ispc

  python.jsonschema
  python.numpy
  python.pyopencl

  # needed for literate tests
  imagemagick
  ffmpeg
  gnuplot

  opencl-headers
  ocl-icd
  (pkgs.callPackage ./oclgrind.nix { })
]
