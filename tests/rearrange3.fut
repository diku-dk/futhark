-- Transposing a copy of an array that has since been updated in place.
-- ==
-- input { [[1i32, 2i32], [3i32, 4i32]] }
-- output { [[0i32, 0i32], [3i32, 4i32]] [[1i32, 3i32], [2i32, 4i32]] }

entry main [n] [m] (xss: *[n][m]i32) =
  let a = copy xss
  let xss[0] = replicate m 0
  in (xss, transpose a)
