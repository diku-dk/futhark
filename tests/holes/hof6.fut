-- A hole of a tuple type containing functions.
-- ==
-- input { 4 } error: hole

entry main (x: i32) = let (f, g) : (i32 -> i32, i32 -> i32) = ??? in f (g x)
