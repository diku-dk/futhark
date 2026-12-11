-- A size expression in a branch must not be evaluated unless the branch is.
-- ==
-- input { [3i64] 1i64 } output { 0i64 }
-- input { [3i64] 0i64 } output { 3i64 }

entry main (xs: []i64) (i: i64) : i64 =
  if i >= length xs then 0 else length (iota xs[i])
