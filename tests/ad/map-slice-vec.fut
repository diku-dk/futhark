-- Vectorised reverse-mode AD of a map whose body takes a slice of a free array.
-- The adjoint of the free array is an accumulator, which must be updated with
-- the vector indices as well as the slice.
-- ==
-- tags { autodiff }
-- input { [1f64, 2f64, 3f64, 4f64] [[1f64, 10f64], [100f64, 1000f64]] }
-- output { [[1f64, 11f64, 10f64, 0f64], [100f64, 1100f64, 1000f64, 0f64]] }

entry main [n] [k] (xs: [n]f64) (dys: [k][2]f64) =
  mjp (\(xs: [n]f64) -> map (\i -> f64.sum xs[i:i + 2]) (iota 2)) xs dys
