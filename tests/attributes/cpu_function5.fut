-- Like cpu_function0.fut, but the function is called in a top-level constant
-- (an entry point without parameters is one).
-- ==
-- input { } output { [1i64, 3i64, 6i64, 10i64, 15i64] }
-- structure gpu-mem { GPUBody 0 Manifest 2 }

#[noinline] #[cpu_function]
def f [n] (xs: [n]i64) : [n]i64 = scan (+) 0 xs

entry main = f (map (+ 1) (iota 5))
