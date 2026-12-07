-- Forward-mode AD of a with_acc with more than one accumulator, which arises
-- from two scatters and from filter.
-- ==
-- tags { autodiff }
-- entry: two_scatters
-- input { [1.0, 2.0, 3.0] [2i64, 0i64, 1i64] }
-- output { [2.0, 3.0, 1.0] [0i64, 0i64, 0i64] }

-- ==
-- entry: filter_sum
-- input { [1.0, 2.0, 3.0] } output { 5.0 }

entry two_scatters (xs: []f64) (is: []i64) =
  jvp (\xs -> (scatter (copy xs) is xs, scatter (replicate 3 0i64) is is)) xs xs

entry filter_sum (xs: []f64) =
  jvp (\xs -> f64.sum (filter (> 1) xs)) xs xs
