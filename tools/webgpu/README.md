# WebGPU testing tools

The tools here are likely not useful to users of the WebGPU backend, but perhaps
they can be used as inspiration. The amount of software complexity in this stack
is rather staggering.

* [`node-runner.sh`](node-runner.sh) is a program that can be used as a
  `--runner` for `futhark test`, and which runs WebGPU code in Node.js (that is,
  without a browser). This is the main way we test the backend.

* [`node-gpu.mjs`](node-gpu.mjs) is an ES Module that makes Dawn's WebGPU
  implementation available as `navigator.gpu`. This is used by `node-runner.sh`.

* [`run_webgpu_test.sh`](run_webgpu_test.sh) is a small script for running
  certain selected tests in a real browser. It takes forever to run the full
  test suite in a browser, because we can only run one at a time.

* [`setup_webgpu_ci.sh`](setup_webgpu_ci.sh) installs the various components we
  use in our CI infrastructure. This is specific to the machines we run CI on
  (some servers at the University of Copenhagen), but perhaps it can be useful
  to others as well.
