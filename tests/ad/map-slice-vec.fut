-- Vectorised reverse-mode AD of a map whose body takes a slice of a free array.
-- The adjoint of the free array is an accumulator, which must be updated with
-- the vector indices as well as the slice.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32, 3f32, 4f32] [[1f32, 10f32], [100f32, 1000f32]] }
-- output { [[1f32, 11f32, 10f32, 0f32], [100f32, 1100f32, 1000f32, 0f32]] }

entry main [n] [k] (xs: [n]f32) (dys: [k][2]f32) =
  mjp (\(xs: [n]f32) -> map (\i -> f32.sum xs[i:i + 2]) (iota 2)) xs dys
