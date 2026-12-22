-- A size expression may refer to the existential size of a constant.
-- ==
-- input { 0i64 } output { [1i64, 2i64, 1i64, 2i64] }

def a = filter (> 0) [1i64, 2]

entry main (_: i64) = a ++ a
