-- Sizes in types may apply local functions.

-- A size in a coercion.
-- ==
-- entry: coercion
-- input { 3i64 } output { [0i64, 1i64, 2i64] }

entry coercion (n: i64) =
  let g (x: i64) = x
  in iota n :> [g n]i64

-- A size in the type of a loop parameter.
-- ==
-- entry: loop_param
-- input { 3i64 } output { [3i64, 4i64, 5i64, 6i64] }

entry loop_param (n: i64) =
  let g (x: i64) = x + 1
  in loop (xs: [g n]i64) = iota (g n) for i < 3 do map (+ i) xs

-- A size in the type of a parameter of another local function.
-- ==
-- entry: function_param
-- input { 3i64 } output { [1i64, 2i64, 3i64] }

entry function_param (n: i64) =
  let g (x: i64) = x
  let f (xs: [g n]i64) = map (+ 1) xs
  in f (iota n :> [g n]i64)

-- A size in the return type of another local function.
-- ==
-- entry: function_return
-- input { 3i64 } output { [0i64, 1i64, 2i64] }

entry function_return (n: i64) =
  let g (x: i64) = x
  let h (_: i64) : [g n]i64 = iota n :> [g n]i64
  in h 0

-- A size in the type of a parameter of a lambda.
-- ==
-- entry: lambda_param
-- input { 3i64 } output { [1i64, 2i64, 3i64] }

entry lambda_param (n: i64) =
  let g (x: i64) = x
  in (\(xs: [g n]i64) -> map (+ 1) xs) (iota n :> [g n]i64)
