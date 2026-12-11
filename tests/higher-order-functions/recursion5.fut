-- A recursive higher-order function whose recursive call passes an
-- array whose size is bound in the function body.
-- ==
-- input { [1, 2, 3] } output { 9 }
-- input { empty([0]i32) } output { 0 }

def rec [n] (f: i32 -> i32) (xs: [n]i32) : i32 =
  if n == 0 then 0 else f xs[0] + rec f xs[1:]

entry main (xs: []i32) = rec (+ 1) xs
