-- A size that occurs only as a term in the closure for the remaining
-- parameters, after the parameter whose type mentions it has been applied.
-- ==
-- input { 4i64 } output { 8i64 }

def k [m] (h: i64 -> i64) (_: [m]i64) (y: i64) : i64 = h (m + y)

entry main (y: i64) = k (+ 1) (iota 3) y
