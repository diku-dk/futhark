-- Two loop-invariant histograms with different numbers of bins are fused into
-- a single hist with two operators. When that is flattened, the destination of
-- each operator must be lifted with its own shape.
--
-- The two Replicates are those destinations, one per segment.
-- ==
-- input { 3i64 [0i64,1i64,1i64] [1,2,3] [1,2] }
-- output { [12, 18] }
-- structure gpu { Replicate 2 SegHist 1 SegRed 2 SegMap 2 }

entry main (n: i64) (is: []i64) (ys: []i32) (qs: []i32) =
  #[flattening(only_full)]
  map (\x -> i32.sum (hist (+) 0 2 is ys) * x + i32.sum (hist (+) 0 n is ys)) qs
