-- The result of an in-place reduce_by_index is its destination, so it can only
-- be short-circuited if the destination is as well.
-- ==
-- entry: nested
-- input { [1,2] [-1,-6,-2] false }
-- output { [[-2,-12,-4],[-2,-12,-4]] }

entry nested [n][m] (xs: [n]i32) (ys: [m]i32) (b: bool) =
  map (\x -> if b then replicate m x
             else reduce_by_index (copy ys) (+) 0 (iota m) ys) xs

-- ==
-- entry: concatenated
-- input { [-4,-9,7] 6 } output { [-3,-8,7,0] }

entry concatenated [m] (ys: [m]i32) (s: i32) =
  (if s < 0 then map (+1) ys else reduce_by_index (copy ys) (+) 0 [0,1] [1,1]) ++ [0]
