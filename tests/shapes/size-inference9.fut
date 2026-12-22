-- Inference of a size argument from a size in the parameter type of a
-- function-typed parameter.
-- ==
-- input { 3i64 } output { 3i64 }

def f [k] (g: [k+1]i64 -> i64) = k

entry main (n: i64) = f (\(xs: [n+1]i64) -> length xs)
