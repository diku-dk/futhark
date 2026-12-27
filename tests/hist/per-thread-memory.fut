-- Histograms whose kernels use per-thread memory: an array updated in a loop,
-- and the parameters of an operator on arrays. The tuning file sets the grid
-- size that a GPU with two compute units gets by default.

def op (a: [2]i32) (b: [2]i32) : [2]i32 =
  if a[0] < b[0] || (a[0] == b[0] && a[1] <= b[1]) then a else b

-- ==
-- entry: loop_array
-- input { 2i64 640i64 4i64 }
-- output { [[768i32, 1152i32, 960i32], [768i32, 1152i32, 960i32]] }

entry loop_array (m: i64) (n: i64) (k: i64) : [m][3]i32 =
  let bs = map i32.i64 (iota k)
  in tabulate m (\i ->
                   let as = tabulate n (\j -> i32.i64 ((i * 7 + j * 13) % 10))
                   in hist (+)
                           0
                           3
                           (map (\a ->
                                   let ys =
                                     loop ys = copy bs
                                     for l < k do
                                       ys with [l] = ys[(l + 1) % k] + a
                                   in i64.i32 (i32.sum ys % 3))
                                as)
                           as)

-- ==
-- entry: array_op
-- input { 2i64 640i64 }
-- output { [[[0i32, 0i32], [2i32, 40i32], [1i32, 20i32]], [[2i32, 23i32], [1i32, 3i32], [0i32, 82i32]]] }

entry array_op (m: i64) (n: i64) : [m][3][2]i32 =
  tabulate m (\i ->
                hist op
                     [i32.highest, i32.highest]
                     3
                     (tabulate n (\j -> (i * 7 + j * 13) % 3))
                     (tabulate n (\j -> [i32.i64 ((i + j * 5) % 99), i32.i64 ((i * 3 + j) % 97)])))
