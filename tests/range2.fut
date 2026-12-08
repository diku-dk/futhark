-- Slicing a range whose start is not 0 and whose stride is not 1.
-- ==
-- entry: main64
-- input { 2i64 5i64 } output { [4i64, 6i64, 8i64] [1i64, 4i64, 7i64, 10i64] }

-- ==
-- entry: main32
-- input { 2i64 5i64 } output { [4i32, 6i32, 8i32] [1i32, 4i32, 7i32, 10i32] }

entry main64 (i: i64) (j: i64) =
  ((0i64..2...12)[i:j], (10i64..7...0)[::-1])

entry main32 (i: i64) (j: i64) =
  ((0i32..2...12)[i:j], (10i32..7...0)[::-1])
