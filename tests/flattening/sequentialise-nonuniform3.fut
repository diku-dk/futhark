-- The nonuniform array is produced and consumed in scalar groups that are
-- separated by a distributed statement. Based on PR #2649 by Eray Bozoglu.
-- ==
-- input { [3,1,2] [10,20,30,40] }
-- output { [[10, 20, 30, 40], [10, 4, 3, 40], [10, 5, 30, 40]] }

def main [n] [m] (ns: [n]i32) (xs: [m]i32) =
  #[flattening(sequentialise_nonuniform)]
  #[flattening(only_full)]
  map (\x ->
         let ys = filter (> x) ns
         in scatter (copy xs) (map (+ 1) (indices ys)) (map (+ x) ys))
      ns
