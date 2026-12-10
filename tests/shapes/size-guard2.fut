-- A size expression in a loop body must be evaluated after the conditions
-- that precede it in the body.
-- ==
-- input { 3i64 [1, 2, 3, 4] } output { 6i64 }

entry main [n] (k: i64) (xs: [n]i32) : i64 =
  loop acc = 0 for i < k do
    if i == 0 then acc else acc + length xs[:n / i]
