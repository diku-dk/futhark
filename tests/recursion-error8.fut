-- A recursive function must declare its return type.
-- ==
-- error: must be written explicitly

def f (n: i64) (xs: [n]i32) =
  if n == 0 then 0 else xs[0] + f (n - 1) xs[1:]

entry main = f 3 (replicate 3 0)
