-- The nonuniform array is produced and consumed in scalar groups that are
-- separated by a distributed statement that uses neither.
-- ==
-- input { [3i64,1i64,2i64] [10i64,20i64,30i64,40i64] }
-- output { [100i64, 57i64, 85i64] }

def main [n] [m] (ns: [n]i64) (xs: [m]i64) =
  #[flattening(sequentialise_nonuniform)]
  map (\x ->
         let ys = filter (> x) ns
         in i64.sum (scatter (copy xs) (map (+ 1) (indices ys)) (map (+ x) ys)))
      ns
