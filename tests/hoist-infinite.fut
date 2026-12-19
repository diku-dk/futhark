-- Careful when hoisting infinite loops.
-- ==
-- input { 0i64 1 } output { empty([0]i32) }

def main (n: i64) (k: i32) =
  map (\_ -> loop j = 0 while j != 7 do j + 2 * k) (iota n)
