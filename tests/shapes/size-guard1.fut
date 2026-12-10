-- A size expression in a case must not be evaluated unless the case is.
-- ==
-- input { [3i64] 1i64 } output { 0i64 }
-- input { [3i64] 0i64 } output { 3i64 }

entry main (xs: []i64) (i: i64) : i64 =
  match i >= length xs
  case true -> 0
  case false -> length (iota xs[i])
