-- A size in an inferred return type that refers to the function itself
-- becomes existential.
-- ==
-- input { 3i64 } output { [0i64, 1i64] }

def f (x: i64) = (x, iota (if x <= 0 then 1 else (f (x - 1)).0))

entry main (x: i64) = (f x).1
