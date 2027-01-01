-- A scan of nonuniform rows, fused with a map that itself contains parallelism.
-- This is split into parts, one of which returns its nonuniform input
-- unchanged.
-- ==
-- input { [0i64, 1i64, 4i64] }
-- output { [0i64, 0i64, 60i64] }

entry main [n] (ks: [n]i64) =
  #[flattening(only_full)]
  map (\k ->
         let xss = scan (map2 (+)) (replicate k 0) (replicate n (iota k))
         in i64.sum (flatten (map (scan (+) 0) xss)))
      ks
