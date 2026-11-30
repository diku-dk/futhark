-- ==
-- tags { no_webgpu }
-- input {
--   5i64
--   [[1i64, 2i64, 3i64, 4i64], [2i64, 0i64, 1i64, 3i64]]
--   [[1i64, 1i64, 1i64, 1i64], [3i64, 1i64, 2i64, 1i64]]
-- } output {
--   [[8i64, 11i64, 14i64, 17i64], [21i64, 5i64, 13i64, 14i64]]
-- }

def rot (steps: i64) (x: [4]i64) (y: [4]i64) : [4]i64 =
  let (a, _) =
    loop (a, b) = (copy x, copy y)
    for _i < steps do
      let next = map2 (+) a b
      in (b, next)
  in a

entry main (steps: i64) (xs: [][4]i64) (ys: [][4]i64) : [][4]i64 =
  #[flattening(only_outer)]
  map2 (rot steps) xs ys

-- The rotated arrays are read after the new value is computed, and
-- their sizes are only known at run time.
-- ==
-- entry: dynamic
-- input {
--   5i64
--   [[1i64, 2i64, 3i64, 4i64], [2i64, 0i64, 1i64, 3i64]]
--   [[1i64, 1i64, 1i64, 1i64], [3i64, 1i64, 2i64, 1i64]]
-- } output {
--   [[95i64, 100i64, 105i64, 110i64], [120i64, 94i64, 107i64, 109i64]]
-- }

entry dynamic [m] [n] (steps: i64) (xs: [m][n]i64) (ys: [m][n]i64) : [m][n]i64 =
  #[flattening(only_outer)]
  map2 (\x y ->
          let (a, _, c) =
            loop (a, b, _c) = (copy x, copy y, copy x)
            for _i < steps do
              let next = map2 (+) a b
              let s = i64.sum next
              in (b, next, map (+ s) a)
          in map2 (+) a c)
       xs
       ys

-- A consuming parameter rotated into a nonconsuming one.
-- ==
-- entry: consuming
-- input { 5i64 [1i64, 2i64, 3i64, 4i64] [1i64, 1i64, 1i64, 1i64] }
-- output { [9i64, 12i64, 15i64, 18i64] }

entry consuming (steps: i64) (x: [4]i64) (y: [4]i64) : [4]i64 =
  let (a, _) =
    loop (a, b: *[4]i64) = (x, copy y)
    for _i < steps do
      (b, map2 (+) a b)
  in map (+ 1) a
