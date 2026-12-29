-- A scatter into an array of uniform size, whose values are produced by a map
-- that is fused into it. The values are also used afterwards, so they become an
-- irregular non-accumulator result of the WithAcc.
-- ==
-- input { [0, 1, 2] [3, 1, 2] }
-- output { [24, 20, 12] }
-- structure gpu { Replicate 11 /If/False/WithAcc 3 }

def main (ss: []i32) (ys: []i32) =
  #[flattening(only_inner)]
  map (\s ->
         let xs = map (* 2) (filter (> s) ys)
         let r = scatter (replicate 10 0) (map i64.i32 xs) xs
         in i32.sum r + i32.sum (reverse xs))
      ss
