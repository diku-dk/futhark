-- Defaulting the element type of a range that is returned directly
-- produces a warning, with a location.
-- ==
-- input { 1i64 } output { 1i64 [10i32, 7i32, 4i32, 1i32] }
-- warning: defaulting0.fut:7:[0-9-]+:[[:space:]]+Defaulting ambiguous type to i32

entry main (x: i64) = (x, 10..7...0)
