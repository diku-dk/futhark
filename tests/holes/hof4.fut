-- A hole of function type bound by a let.
-- ==
-- input { 4 } error: hole

entry main (x: i32) = let f : i32 -> i32 = ??? in f x
