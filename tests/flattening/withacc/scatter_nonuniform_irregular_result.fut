-- A scatter into an array of nonuniform size, whose values are produced by a map
-- that is fused into it. The values are also used afterwards, so they become an
-- irregular non-accumulator result of the WithAcc.
-- ==
-- input { [0, 1, 2] [3, 1, 2] }
-- output { [26, 16, 6] }
-- structure gpu { Replicate 11 /If/False/WithAcc 3 }

def main (ss: []i32) (ys: []i32) =
  #[flattening(only_inner)]
  map (\s ->
         let xs = map (* 2) (filter (> s) ys)
         let n = length xs
         let r = scatter (replicate n 0) (map (\i -> n - 1 - i) (indices xs)) xs
         in i32.sum (map2 (*) (map i32.i64 (iota n)) r) + i32.sum (reverse xs))
      ss
