-- A vectorised scan that is interchanged into a map must not be fused
-- horizontally with a sibling, as the interchange transposes its result.
-- ==
-- input { [1,2] [1,2,3] }
-- output { [[1,2],[2,4],[3,6]] [2,3] }

entry main [n] [m] (ys: [m]i32) (_xs: [n]i32) =
  (scan (map2 (+)) (replicate m 0) (replicate n ys), map (+ 1) ys)
