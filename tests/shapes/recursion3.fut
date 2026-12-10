-- A size parameter shadows the function's own name.
-- ==
-- input { [1i64, 2i64, 3i64] } output { 3i64 }

def n [n] (xs: [n]i64) : i64 = n

entry main (xs: []i64) = n xs
