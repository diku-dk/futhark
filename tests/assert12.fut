-- At one point we threw away certificates on the neutral element here.
-- ==
-- input { 0i32 [1i32] } error: x > 0

def main (x: i32) (xs: []i32) =
  let y = assert (x > 0) 5i32
  in reduce (+) y (map (+ 1) xs)
