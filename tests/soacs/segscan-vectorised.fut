-- A segmented scan with a vectorised operator, where segments may start in the
-- middle of the part of the input that is handled by a thread block. The tuning
-- file ensures that this happens even for small inputs.
-- ==
-- input { 4i64 8i64 1i64 }
-- output { true }
-- input { 9i64 7i64 2i64 }
-- output { true }
-- input { 2i64 16i64 2i64 }
-- output { true }
-- structure gpu { SegScan 1 }

-- The rows are replicates to keep the scan operator from being interchanged
-- with the scan.
entry main (k: i64) (n: i64) (m: i64) =
  let xsss = tabulate k (\i -> tabulate n (\j -> replicate m (i32.i64 (i + j))))
  let actual = map (scan (map2 (+)) (replicate m 0)) xsss
  let expected =
    tabulate_3d k n m (\i j _ -> i32.i64 ((j + 1) * i + j * (j + 1) / 2))
  in and (map2 (==) (flatten_3d actual) (flatten_3d expected))
