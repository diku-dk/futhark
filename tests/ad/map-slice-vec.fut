-- Vectorised reverse-mode AD of a map whose body takes a slice of a free array.
-- The adjoint of the free array is an accumulator, which must be updated with
-- the vector indices as well as the slice.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32, 3f32, 4f32] [[1f32, 10f32], [100f32, 1000f32]] }
-- output { [[1f32, 11f32, 10f32, 0f32], [100f32, 1100f32, 1000f32, 0f32]] }

entry main [n] [k] (xs: [n]f32) (dys: [k][2]f32) =
  mjp (\(xs: [n]f32) -> map (\i -> f32.sum xs[i:i + 2]) (iota 2)) xs dys

-- A histogram inside the map whose values are free in it, so their adjoint is
-- an accumulator.
-- ==
-- entry: free_hist
-- input { [0i64, 1i64, 0i64] [[1f32, 2f32, 3f32], [4f32, 5f32, 6f32]] [1f32, 2f32, 3f32] }
-- output {
--   [[[1f32, 1f32, 1f32], [1f32, 1f32, 1f32]], [[2f32, 2f32, 2f32], [2f32, 2f32, 2f32]]]
--   [[2f32, 2f32, 2f32], [4f32, 4f32, 4f32]]
-- }

entry free_hist [n] [m] (is: [m]i64) (zss: [n][m]f32) (ws: [m]f32) =
  mjp (\(zss, ws) -> f32.sum (flatten (map (\r -> reduce_by_index (copy r) (+) 0 is ws) zss)))
      (zss, ws)
      [1, 2]
  |> unzip

-- A map with several results whose adjoints are nonzero at single positions
-- only. Fusion combines the two minimums into one redomap.
-- ==
-- entry: onehot_zero
-- input { [3f32, 1f32, 2f32] 2f32 }
-- output { [[0f32, 3f32, 0f32], [0f32, 6f32, 0f32], [0f32, 9f32, 0f32]] [1f32, 2f32, 3f32] }

entry onehot_zero [n] (xs: [n]f32) (a: f32) =
  mjp (\(xs, a) -> f32.minimum xs + f32.minimum (map (* a) xs)) (xs, a) [1, 2, 3]
  |> unzip
