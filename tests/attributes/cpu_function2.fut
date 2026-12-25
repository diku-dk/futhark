-- Copies of non-contiguous arrays between GPU and CPU memory, for
-- #[cpu_function]s.

-- An argument in GPU memory.
-- ==
-- entry: argument
-- input { [[1i64, 2i64], [3i64, 4i64], [5i64, 6i64]] }
-- output { [1i64, 4i64, 9i64] }

#[noinline] #[cpu_function]
def prefix_sums [n] (xs: [n]i64) : [n]i64 = scan (+) 0 xs

entry argument [n][m] (xss: [n][m]i64) = prefix_sums xss[:, 0]

-- An update of a non-contiguous part of an array in CPU memory.
-- ==
-- entry: update
-- input { 2i8 } output { [[2i8, 0i8, 0i8], [15i8, 0i8, 0i8]] }

def arr = map (* 3) (map i8.i64 (iota 10))

#[noinline] #[cpu_function]
def update_column (k: i8) : [2][3]i8 =
  let zs = replicate 2 (replicate 3 0)
  let zs[:, 0] = arr[::5]
  let zs[0, 0] = k
  in zs

entry update k = map (map (+ 0)) (update_column k)

-- An argument in CPU memory, passed to a function on the GPU.
-- ==
-- entry: to_gpu
-- input { 4i64 } output { [2i32, 6i32, 10i32, 14i32] }

#[noinline]
def double [n] (xs: [n]i32) : [n]i32 = map (* 2) xs

#[noinline] #[cpu_function]
def double_column (n: i64) : [n]i32 =
  let zs = tabulate_2d n 2 (\i j -> i32.i64 (i * 2 + j))
  in double zs[:, 1]

entry to_gpu n = map (+ 0) (double_column n)
