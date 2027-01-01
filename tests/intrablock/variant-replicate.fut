-- A replicate whose size is computed inside the kernel. It needs no allocation
-- of its own, as it is constructed directly in the memory of the result.
-- ==
-- input { [[0, 2, 3], [4, 0, 0], [0, 0, 0], [5, 6, 7]] }
-- output { [[1, 1, 3], [1, 0, 0], [0, 0, 0], [1, 1, 1]] }

entry main [n] (xss: [][n]i32) =
  #[incremental_flattening(only_intra)]
  map (\xs ->
         let m = i64.sum (map (\x -> i64.bool (x > 1)) xs)
         let m' = i64.max 0 (i64.min n m)
         in copy xs with [0:m'] = replicate m' 1)
      xss
