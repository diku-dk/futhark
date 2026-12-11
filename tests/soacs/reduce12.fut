-- Reductions where the map produces the same value for every element.
-- ==
-- input { [5f32, 6f32, 7f32] 3i64 } output { 3f32 8i32 }

entry main (xs: []f32) (n: i64) =
  (f32.sum (map (\_ -> 1f32) xs), reduce (*) 1 (replicate n 2i32))
