-- Passing a non-contiguous array in GPU memory to a #[cpu_function].
-- ==
-- input { [[1i64, 2i64], [3i64, 4i64], [5i64, 6i64]] }
-- output { [1i64, 4i64, 9i64] }

#[noinline] #[cpu_function]
def f [n] (xs: [n]i64) : [n]i64 = scan (+) 0 xs

entry main [n][m] (xss: [n][m]i64) = f xss[:, 0]
