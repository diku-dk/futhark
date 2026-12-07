-- A parallel construct that may fail must not be hoisted out of a loop with a
-- statically false condition.
-- ==
-- input { [-2,8,-5] [-3,-5,-4] 6 }
-- output { [-2,8,-5] 0 }

def main [n] [m] (xs: [n]i32) (ys: [m]i32) (s: i32) =
  loop (w: [n]i32, c) = (xs, 0i32)
  while c < 0 do
    ( map (\x -> loop acc = i32.sum x for _i < 3 do i32.sum xs)
          (transpose (if (-5) < s
                      then map (\_ -> map i32.i64 (iota n)) ys
                      else replicate m (replicate n (-1))))
    , c + 1
    )
