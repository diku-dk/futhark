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

-- ==
-- entry: scan_and_sum_jvp
-- input { [1.0f32, 2.0f32, 3.0f32] }
-- output { [1.0f32, 3.0f32, 6.0f32] 6.0f32 }

entry scan_and_sum_jvp (a: []f32) =
  jvp (\a -> (scan (+) 0 a, f32.sum a)) a a

-- ==
-- entry: scan_and_sum_jmp
-- input { [1.0f32, 2.0f32, 3.0f32] }
-- output { [[1.0f32, 3.0f32, 6.0f32], [2.0f32, 6.0f32, 12.0f32]] [6.0f32, 12.0f32] }

entry scan_and_sum_jmp (a: []f32) =
  unzip (jmp (\a -> (scan (+) 0 a, f32.sum a)) a [a, map (* 2) a])

-- Fusion turns these into a Stream with a map-out result.
-- ==
-- entry: sum_of_scan_and_scan_jmp
-- input { [1.0f32, 2.0f32, 3.0f32] }
-- output { [10.0f32, 20.0f32] [[1.0f32, 3.0f32, 6.0f32], [2.0f32, 6.0f32, 12.0f32]] }

entry sum_of_scan_and_scan_jmp (a: []f32) =
  unzip (jmp (\a -> let v = scan (+) 0 a in (f32.sum v, v)) a [a, map (* 2) a])
