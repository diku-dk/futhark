-- The pre-lambda of the fused scan consumes its input. The rows of 'xss' are
-- copied, and the copy is consumed by the kernel, so the code computing the
-- map result cannot be moved into the post-lambda of the SegScan.
-- ==
-- input { [1,2] [[1,2],[3,4]] }
-- output { [3,7] }
-- structure { Screma 1 }
-- structure gpu { SegScan 1 }

entry main [n] (xs: [n]i32) (xss: [n][]i32) =
  map2 (+) (scan (+) 0 xs) (map (\r -> (copy r with [0] = 1)[1]) xss)
