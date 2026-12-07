-- Forward-mode AD of a with_acc with more than one accumulator, which arises
-- from two scatters and from filter.
-- ==
-- tags { autodiff }
-- entry: two_scatters
-- input { [1f32, 2f32, 3f32] [2i64, 0i64, 1i64] }
-- output { [2f32, 3f32, 1f32] [0i64, 0i64, 0i64] }

-- ==
-- entry: filter_sum
-- input { [1f32, 2f32, 3f32] } output { 5f32 }

entry two_scatters (xs: []f32) (is: []i64) =
  jvp (\xs -> (scatter (copy xs) is xs, scatter (replicate 3 0i64) is is)) xs xs

entry filter_sum (xs: []f32) =
  jvp (\xs -> f32.sum (filter (> 1) xs)) xs xs
