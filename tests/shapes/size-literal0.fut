-- A suffixed literal used as a size must not replace other literals with the
-- same value but a different type.
-- ==
-- input { 1 } output { 11 [0i64, 1i64, 2i64, 3i64, 4i64, 5i64, 6i64, 7i64, 8i64, 9i64] }

entry main (x: i32) = (x + 10, iota 10i64)
