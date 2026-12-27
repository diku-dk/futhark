-- Vectorised reverse-mode AD of a map that takes an accumulator as input, whose
-- adjoint in each iteration has the vector dimensions after the accumulator
-- shape.
-- ==
-- tags { autodiff no_webgpu }
-- input { [1i64, 0i64] [1f32, 3f32] [5f32, 6f32, 7f32] }
-- output {
--   [[0f32, 1f32], [0f32, 2f32], [0f32, 3f32]]
--   [[0f32, 0f32, 2f32], [0f32, 0f32, 4f32], [0f32, 0f32, 6f32]]
-- }

entry main [n] [m] (is: [n]i64) (xs: [n]f32) (ws: [m]f32) =
  mjp (\(xs, ws) ->
         let r = scatter (copy ws) is (map f32.floor xs)
         in f32.sum (map (* 2) r) + f32.sum (filter (> 2) xs))
      (xs, ws)
      [1, 2, 3]
  |> unzip
