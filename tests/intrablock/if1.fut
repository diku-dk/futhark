-- A branch containing a scatter that becomes invariant to the block SegMap
-- must stay inside it.
-- ==
-- tags { no_webgpu }
-- input { [1i32, 2i32, 3i32] [1i32, 1i32, 1i32, 1i32] -1i32 }
-- output { [7i32, 7i32, 7i32, 7i32] }
-- input { [1i32, 2i32, 3i32] [1i32, 1i32, 1i32, 1i32] 5i32 }
-- output { [4i32, 4i32, 4i32, 4i32] }
-- structure gpu { /SegMap/If/True/WithAcc/SegMap 1 }

entry main [n] [m] (as: [n]i32) (cs: [m]i32) (x: i32) =
  #[flattening(only_intra)]
  map (\p -> i32.sum (if 0 > p then scatter (copy cs) (map (+ 1) (indices as)) as else cs))
      (reverse (replicate m x))
