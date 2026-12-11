-- Like recursion5.fut, but the result size depends on the size
-- parameter, and the size bound in the body is a user variable.
-- ==
-- input { [1, 2, 3, 4, 5] } output { [2, 3, 4, 5, 6] }

def rec [n] (f: i32 -> i32) (xs: [n]i32) : [n]i32 =
  if n <= 1
  then map f xs
  else let h = n / 2
       in (rec f xs[:h] ++ rec f xs[h:]) :> [n]i32

entry main (xs: []i32) = rec (+ 1) xs
