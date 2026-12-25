-- A #[cpu_function] calling a #[cpu_function] with an array result, which is
-- already in CPU memory.
-- ==
-- input { 5i64 } output { 10i64 }
-- structure gpu-mem { Manifest 0 }

#[noinline] #[cpu_function]
def g (n: i64) : []i64 = iota n

#[noinline] #[cpu_function]
def f (n: i64) : i64 = i64.sum (g n)

entry main (n: i64) = f n
