-- Like cpu_function0.fut, but the function is an entry point. The parameters of
-- an entry point are in GPU memory, so the argument is copied to CPU memory for
-- the call of the function.
-- ==
-- input { [1i64, 2i64, 3i64] }
-- output { 6i64 }
-- structure gpu-mem { GPUBody 0 Manifest 1 }

#[noinline] #[cpu_function]
entry main (xs: []i64) : i64 = i64.sum xs
