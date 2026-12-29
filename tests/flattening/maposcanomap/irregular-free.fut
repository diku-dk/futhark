-- A free variable that is irregular in the outer map, used by both lambdas of a
-- maposcanomap.
-- ==
-- input { [1, 2, -1] 2 } output { [3, 2] }

entry main (ys: []i32) (a: i32) =
  map (\s ->
         let v = map (* a) (filter (> s) ys)
         let (b, _) = partition (\p -> p < 10 && p + i32.sum v > 4) ys
         in i32.sum b)
      [1, 0]
