Futhark Integration Test Suite
==============================

This directory contains a large number of small programs that test the Futhark
compiler itself. You should not assume that these programs are examples of good
Futhark style, nor that they are written to be understandable. Many are from
very early days, when the language was much different, and have been
semi-mechanically updated. Others are intentionally ugly to test out some corner
case of the compiler. Look at the [example
programs](https://futhark-lang.org/examples.html) or the [benchmark
suite](https://github.com/diku-dk/futhark-benchmarks/) if you want examples to
learn from.

Guidelines for writing test programs:

* Make them as small as possible.

* Only have multiple entry points in a program for things that are very closely
  coupled. This is because it is more annoying to inspect programs with large
  IR.

* Avoid using `f64` if `f32` will do, as some of our backends do not support
  `f64`.

* If a test program uses automatic differentiation, then give it the `autodiff`
  tag.
