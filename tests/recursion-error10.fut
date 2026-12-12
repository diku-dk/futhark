-- As recursion-error9.fut, but where the size is that of an unannotated
-- parameter.
-- ==
-- error: must be written explicitly

def f (n: i64) xs : i32 =
  if n == 0 then 0
  else let r = f (n - 1) xs
       let ys : [n]i32 = xs
       in r + ys[0]

entry main = f 3 (replicate 3 0)
