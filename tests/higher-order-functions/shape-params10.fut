-- A local function whose size parameter is determined by the type of a
-- function argument, and that size is a variable captured by the local
-- function.
-- ==
-- input { 3i64 } output { 6i64 }

entry main (n: i64) =
  let w [k] (_: [k]i64 -> i64) = k + n
  let mk (m: i64) = \(xs: [m]i64) -> i64.sum xs
  in w (mk n)
