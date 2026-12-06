-- Scans and reductions of the same array, fused into one screma.
-- ==
-- tags { autodiff }
-- entry: scan_and_sum
-- input { [1.0f32, 2.0f32, 3.0f32, 4.0f32, 5.0f32] }
-- output { [6.0f32, 5.0f32, 4.0f32, 3.0f32, 2.0f32] }

entry scan_and_sum [n] (a: [n]f32) =
  vjp (\a -> (scan (+) 0 a, f32.sum a)) a (replicate n 1, 1)

-- ==
-- entry: sum_of_scan_and_sum
-- input { [1.0f32, 2.0f32, 3.0f32, 0.5f32] }
-- output { [5.0f32, 4.0f32, 3.0f32, 2.0f32] }

entry sum_of_scan_and_sum (a: []f32) =
  vjp (\a -> f32.sum (scan (+) 0 a) + f32.sum a) a 1
