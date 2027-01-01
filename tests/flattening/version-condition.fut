-- The outer-parallel version cannot be used because its allocations cannot be
-- expanded, which means another version is used even when the threshold is
-- exceeded. The sizes hoisted out of that version must not depend on the
-- threshold.
-- ==
-- input { [1i64, 3i64] [-1i64, 0i64] }
-- output { [0i64, 0i64] }

entry main [n] (ks: [n]i64) (xs: [n]i64) =
  map2 (\k x ->
          let m = i64.maximum (flatten (scan (map2 i64.min) (replicate k 100) (replicate n (replicate k x)))) % 2
          in i64.sum (filter (\q -> i64.sum (flatten (replicate k (iota m))) == q) (iota k)))
       ks xs
