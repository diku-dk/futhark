-- Ranges with more elements than fit in an i64.
-- ==
-- entry: incl
-- input { 1i64 5i64 } output { 5i64 }
-- input { 0i64 9223372036854775807i64 } error: invalid
-- input { -9223372036854775808i64 9223372036854775807i64 } error: invalid

-- ==
-- entry: excl
-- input { 1i64 5i64 } output { 4i64 }
-- input { -9223372036854775808i64 0i64 } error: invalid

entry incl (x: i64) (z: i64) = length (x...z)
entry excl (x: i64) (z: i64) = length (x..<z)
