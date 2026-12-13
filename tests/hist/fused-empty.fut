-- Horizontally fused histograms where some have no buckets.
-- ==
-- input { 1i64 0i64 [0i64, 0i64, 0i64] [1, 2, 3] }
-- output { [6] empty([0]i32) empty([0]i32) }

def main [n] (k: i64) (l: i64) (is: [n]i64) (xs: [n]i32) =
  (hist (+) 0 k is xs, hist (+) 0 l is xs, hist (+) 0 l is xs)
