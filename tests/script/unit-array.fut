-- An array of units can be passed from one entry point to another.
-- ==
-- entry: t
-- script input { m 2i64 } output { 2i32 }
-- script input { replicate 2 () } output { 2i32 }

entry m (n: i64) : []() = replicate n ()

entry t (xs: []()) : i32 = i32.i64 (length xs)
