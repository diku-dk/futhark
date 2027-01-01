-- Reductions and scans fused with functions that consume or produce rows whose
-- size is bound inside the map nest. These cannot be turned into a single SegRed
-- or SegScan, but must be split into their constituent maps, reductions, and
-- scans.
-- ==
-- tags { no_webgpu }
-- entry: red_result scan_result scan_between
-- input { [0i64, 1i64, 5i64, 0i64, 3i64] }
-- auto output

-- ==
-- entry: uniform_red_result uniform_scan_between
-- input { [0i64, 1i64, 5i64, 0i64, 3i64] [3i64, 1i64, 4i64, 7i64] }
-- auto output

-- ==
-- entry: red_input scan_input
-- input { [0i64, 1i64, 5i64, 2i64] [3i64, 0i64, 4i64, 2i64] }
-- auto output

-- ==
-- entry: uniform_red_input
-- input { [0i64, 1i64, 5i64, 0i64, 3i64] }
-- auto output

def onehots [n] (k: i64) (is: [n]i64) : ([n]i64, [n][k]i64) =
  unzip (map2 (\r i -> (i * 2, if k == 0 then copy r else copy r with [i % k] = 1))
              (replicate n (replicate k 0))
              is)

def rows (k: i64) (j: i64) : [k][j]i64 =
  transpose (map (\i -> scan (+) 0 (map (+ i) (iota k))) (iota j))

-- The rows are results.

entry red_result (ks: []i64) =
  map (\k ->
         let (a, b) = onehots k (iota k)
         in i64.sum a + i64.sum (flatten b))
      ks

entry scan_result (ks: []i64) =
  map (\k ->
         let (a, b) = onehots k (iota k)
         in i64.sum (scan (+) 0 a) + i64.sum (flatten b))
      ks

entry uniform_red_result (ks: []i64) (xs: [4]i64) =
  map (\k ->
         let (a, b) = onehots k xs
         in i64.sum a + i64.sum (flatten b))
      ks

-- The rows are passed past the scan to the function that consumes its result.

entry scan_between (ks: []i64) =
  map (\k ->
         let (a, b) = onehots k (iota k)
         in i64.sum (map2 (\x r -> x * r[x % k] + r[0]) (scan (+) 0 a) b))
      ks

entry uniform_scan_between (ks: []i64) (xs: [4]i64) =
  map (\k ->
         let (a, b) = onehots k xs
         in i64.sum (map2 (\x r -> if k == 0 then x else x * r[x % k]) (scan (+) 0 a) b))
      ks

-- The rows are inputs.

entry red_input (ks: []i64) (js: []i64) =
  map2 (\k j -> i64.sum (map (\r -> if j == 0 then 1 else r[j - 1]) (rows k j))) ks js

entry scan_input (ks: []i64) (js: []i64) =
  map2 (\k j -> i64.sum (scan (+) 0 (map (\r -> if j == 0 then 1 else r[j - 1]) (rows k j)))) ks js

entry uniform_red_input (js: []i64) =
  map (\j -> i64.sum (map (\r -> if j == 0 then 1 else r[j - 1]) (rows 3 j))) js
