-- A size parameter cannot be instantiated with an existential size, here the
-- size of the result of a function argument.
-- ==
-- error: not known at the application

def fixed [m] (f: i64 -> [m]i32) (x: i64) : [m]i32 = f x

def g (n: i64) = replicate n 0i32

entry main (x: i64) = fixed g x
