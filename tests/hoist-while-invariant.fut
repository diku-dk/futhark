-- Statements hoisted out of a while-loop with a loop-invariant condition must
-- still be protected, as the loop may execute zero iterations.
-- ==
-- entry: index
-- input { [1,2,3] false } output { 0 }

-- ==
-- entry: user_assert
-- input { 0 false } output { 0 }

-- ==
-- entry: loop_shape
-- input { [1i64,2i64] true } output { [[0i64,0i64,0i64],[0i64,0i64,0i64]] }

entry index [n] (xs: [n]i32) (b: bool) : i32 =
  loop acc = 0 while b do acc + xs[10]

entry user_assert (k: i32) (b: bool) : i32 =
  loop acc = 0 while b do acc + assert (k > 0) k

entry loop_shape [n] (ns: [n]i64) (b: bool) =
  loop _acc = replicate n (replicate 3 0i64) while b && false do
    map (\x -> replicate 3 x) ns
