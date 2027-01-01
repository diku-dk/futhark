-- The copyManifest simplification rule must not fire when the copy has a
-- different layout than its operand. Here double buffering copies the initial
-- value of the loop to the layout of the loop result.
-- ==
-- tags { no_webgpu }
-- input { 2i64 4i64 [1f64, 2f64] [1f64, 0.5f64] }
-- output { [[[[1f64, 3f64, 6f64, 10f64], [1f64, 3f64, 6f64, 10f64]],
--            [[0.5f64, 1.5f64, 3f64, 5f64], [0.5f64, 1.5f64, 3f64, 5f64]]],
--           [[[2f64, 6f64, 12f64, 20f64], [2f64, 6f64, 12f64, 20f64]],
--            [[1f64, 3f64, 6f64, 10f64], [1f64, 3f64, 6f64, 10f64]]]] }

entry main [l] (n: i64) (m: i64) (xs: [2]f64) (ys: [l]f64) =
  map (\x ->
         loop a = map unflatten (transpose (replicate (n * m) (map (* x) ys)))
         for _i < 2 do
           transpose (map (\i -> map (\b -> scan (+) 0 b[i]) a) (iota n)))
      xs
