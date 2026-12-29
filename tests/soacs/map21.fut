-- A map over a replicate whose replicated array is consumed before the map.
-- ==
-- input { [1, 2, 3] [2i64, 0i64, 1i64] [4, 5, 6] }
-- output { [6, 6, 6] [5, 6, 4] }

def main [n] (xs: *[n]i32) (is: [n]i64) (vs: [n]i32) =
  let r = replicate n xs
  let ys = scatter xs is vs
  in (map (\row -> i32.sum row) r, ys)
