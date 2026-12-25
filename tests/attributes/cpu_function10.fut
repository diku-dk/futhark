-- A #[cpu_function] passing a non-contiguous array in CPU memory to a function.
-- ==
-- input { 4i64 } output { [2i32, 6i32, 10i32, 14i32] }

#[noinline]
def g [n] (xs: [n]i32) : [n]i32 = map (* 2) xs

#[noinline] #[cpu_function]
def f (n: i64) : [n]i32 =
  let zs = tabulate_2d n 2 (\i j -> i32.i64 (i * 2 + j))
  in g zs[:, 1]

entry main n = map (+ 0) (f n)
