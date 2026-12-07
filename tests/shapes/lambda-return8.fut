-- As lambda-return6.fut, but with a size parameter, which cannot be
-- instantiated with an existential size.
-- ==
-- error: not known at the application

def fixed [m] (f: i64 -> [m]i32) (x: i64) : [m]i32 = f x

entry main (x: i64) = fixed (\n -> replicate n 0i32) x
