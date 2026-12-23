-- The written value is a copy of an array that aliases the target through a
-- chain of reshapes that the simplifier collapses.
-- ==
-- input { 2i64 } output { [0f32, 1f32, 2f32, 3f32, 0f32, 2f32, 1f32, 3f32] }

entry main (n: i64) =
  let xs = map f32.i64 (iota (n * 2 * 2))
  let ys = xs[0:n * 2] |> sized (n * 2) |> unflatten |> transpose |> flatten
  let xs[n * 2:n * 2 * 2] = copy ys
  in xs
