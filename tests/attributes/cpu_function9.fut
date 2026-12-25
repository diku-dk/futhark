-- A #[cpu_function] updating a non-contiguous part of an array with a
-- non-contiguous array in GPU memory.
-- ==
-- input { 2i8 } output { [[2i8, 0i8, 0i8], [15i8, 0i8, 0i8]] }

def arr = map (* 3) (map i8.i64 (iota 10))

#[noinline] #[cpu_function]
def f (k: i8) : [2][3]i8 =
  let zs = replicate 2 (replicate 3 0)
  let zs[:, 0] = arr[::5]
  let zs[0, 0] = k
  in zs

entry main k = map (map (+ 0)) (f k)
