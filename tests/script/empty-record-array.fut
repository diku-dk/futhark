-- An empty array of records with an array field, computed by a script, can be
-- passed to an entry point.
-- ==
-- entry: t
-- script input { filter (\(x, _) -> x > 5) (u 3i64) } output { 0i32 }

entry u (n: i64) : [](i32, [2]f32) = replicate n (1, [1, 2])

entry t (xs: [](i32, [2]f32)) : i32 = i32.i64 (length xs)
