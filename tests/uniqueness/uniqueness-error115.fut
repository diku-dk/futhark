-- A recursive application consumes the arguments passed for consuming
-- parameters.
-- ==
-- error: Using variable "xs", but this was consumed

def f [m] (xs: *[m]i32) (n: i32) : i32 = if n == 0 then xs[0] else f xs (n - 1) + xs[0]
