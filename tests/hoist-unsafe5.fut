-- A parallel construct that may fail must not be hoisted out of a loop that
-- does not run.
-- ==
-- input { [1,2,3] [7i64,8i64,9i64] 0 } output { [1,2,3] 0 }

def main [n] (xs: [n]i32) (is: []i64) (c: i32) =
  loop (w: [n]i32, c) = (xs, c)
  while c < 0 do
    (map (\i -> xs[i]) is :> [n]i32, c + 1)
