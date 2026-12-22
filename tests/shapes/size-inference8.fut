-- Inference of a size argument from a size that also refers to an earlier
-- parameter.
-- ==
-- input { 3i64 } output { 7i64 }

def f [k] (n: i64) (xs: [k+n]i64) = k + length xs

entry main (n: i64) = f n (iota (2+n))
