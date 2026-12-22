-- The written value is a copy of an array that aliases the target through a
-- chain of reshapes that the simplifier collapses.
-- ==
-- input { 2i64 } output { [0.0, 1.0, 2.0, 3.0, 0.0, 2.0, 1.0, 3.0] }

entry main (n: i64) =
  let xs = map f64.i64 (iota (n*2*2))
  let ys = xs[0:n*2] |> sized (n*2) |> unflatten |> transpose |> flatten
  let xs[n*2:n*2*2] = copy ys
  in xs
