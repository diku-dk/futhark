-- A statically empty loop parameter is not invariant if its size changes.
-- ==
-- entry: returned
-- input { 3i64 } output { empty([0][4]i32) }

-- ==
-- entry: transposed
-- input { 3i64 } output { 4i64 }

entry returned (n: i64) : [0][]i32 =
  loop xs = replicate 0 (replicate 1 0i32)
  for i < n do
    replicate 0 (replicate (i + 2) 0i32)

entry transposed (n: i64) : i64 =
  let xs =
    loop xs = replicate 0 (replicate 1 0i32)
    for i < n do
      replicate 0 (replicate (i + 2) 0i32)
  in length (transpose xs)
