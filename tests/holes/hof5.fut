-- A hole passed to a higher-order function.
-- ==
-- input { 4 } error: hole

def app (f: i32 -> i32) (x: i32) = f x

entry main (x: i32) = app ??? x
