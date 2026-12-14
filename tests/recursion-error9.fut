-- A recursive function may not have an anonymous size in a parameter type, as
-- the size would be inferred from the body: here it would be 'n', which the
-- recursive application does not respect.
-- ==
-- error: must be written explicitly

def f (n: i64) (xs: []i32) : i32 =
  if n == 0 then 0
  else let r = f (n - 1) xs
       let ys : [n]i32 = xs
       in r + ys[0]

entry main = f 3 (replicate 3 0)
