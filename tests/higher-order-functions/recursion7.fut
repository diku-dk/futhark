-- Like recursion5.fut, but the recursive calls permute the size
-- parameters, so a size bound in the body can be passed alongside one
-- that is a size parameter of the function.
-- ==
-- input { [1, 2, 3] [10, 20] } output { 50i64 }
-- input { empty([0]i32) [10] } output { 12i64 }
-- input { [1, 2, 3, 4, 5] empty([0]i32) } output { 35i64 }

def g [a] [b] (f: i32 -> i32) (xs: [a]i32) (ys: [b]i32) : i64 =
  if a == 0
  then b + i64.i32 (i32.sum (map f ys))
  else if a % 2 == 0
  then i64.i32 (f xs[0]) + a + g f ys xs[1:]
  else i64.i32 (f xs[0]) * a + g f xs[1:] ys

entry main (xs: []i32) (ys: []i32) = g (+ 1) xs ys
