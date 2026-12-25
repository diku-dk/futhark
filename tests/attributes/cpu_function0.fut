-- Calls to and from #[cpu_function]s. Such a function should be compiled to
-- sequential CPU code, and (very importantly!) its parameters and results
-- should be in DefaultSpace (that is, CPU memory). Unfortunately we cannot
-- write structure tests directly for this, so instead we check that manifests
-- are inserted to copy back and forth between GPU memory.

-- The argument is copied to CPU memory, and the result back to GPU memory.
-- ==
-- input { [1i64, 2i64, 3i64] }
-- output { [6i64, 8i64, 10i64] }
-- structure gpu-mem { GPUBody 0 Manifest 6 }

#[noinline] #[cpu_function]
def frob [n] (xs: *[n]i64) =
  map (+ 2) xs

entry main (xs: *[]i64) = map (* 2) (frob xs)

-- A call in a top-level constant (an entry point without parameters is one).
-- ==
-- entry: constant
-- input { } output { [3i64, 4i64, 5i64, 6i64, 7i64] }

entry constant = frob (map (+ 1) (iota 5))

-- An entry point that is a #[cpu_function]. Its parameters are in GPU memory,
-- so the argument is copied to CPU memory.
-- ==
-- entry: entry_point
-- input { [1i64, 2i64, 3i64] } output { 6i64 }

#[noinline] #[cpu_function]
entry entry_point (xs: []i64) : i64 = i64.sum xs

-- Calls with an array result from a #[cpu_function]. The result of a function
-- on the GPU is copied to CPU memory, while that of a #[cpu_function] is
-- already there.
-- ==
-- entry: calls_gpu calls_cpu
-- input { 5i64 } output { 10i64 }

#[noinline]
def iota_gpu (n: i64) : []i64 = iota n

#[noinline] #[cpu_function]
def iota_cpu (n: i64) : []i64 = iota n

#[noinline] #[cpu_function]
def sum_gpu (n: i64) : i64 = i64.sum (iota_gpu n)

#[noinline] #[cpu_function]
def sum_cpu (n: i64) : i64 = i64.sum (iota_cpu n)

entry calls_gpu n = sum_gpu n

entry calls_cpu n = sum_cpu n
