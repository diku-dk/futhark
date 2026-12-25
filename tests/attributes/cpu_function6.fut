-- A #[cpu_function] calling a function with an array result, which is copied
-- from GPU memory.
-- ==
-- input { 5i64 } output { 10i64 }
-- structure gpu-mem { Manifest 1 }

#[noinline]
def g (n: i64) : []i64 = iota n

#[noinline] #[cpu_function]
def f (n: i64) : i64 = i64.sum (g n)

entry main (n: i64) = f n
