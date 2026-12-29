-- An in-place update in an intra-block kernel whose value is the result of a
-- nested map.
-- ==
-- input { [[1, 2, 3], [4, 5, 6]] [0i64, 2i64] [1, 2] }
-- output {
--   [[[[6, 12], [0, 0], [0, 0]],
--     [[0, 0], [0, 0], [24, 30]]],
--    [[[12, 24], [0, 0], [0, 0]],
--     [[0, 0], [0, 0], [48, 60]]]]
-- }
-- structure gpu {
--   Replicate 1
--   /SegMap 1
--   /SegMap/SegRed 1
--   /SegMap/SegMap 2
--   /SegMap/WithAcc/SegMap 1
-- }

entry main [k] [n] [m] (xss: [n][m]i32) (is: [n]i64) (ss: [k]i32) =
  #[flattening(only_intra)]
  map (\s ->
         let t = i32.sum (map (* s) xss[0])
         in map2 (\xs i ->
                    let z = replicate m (replicate 2 0)
                    in z with [i, :] = map (* t) xs[:2])
                 xss
                 is)
      ss
