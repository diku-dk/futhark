-- A WithAcc writes or reads the destination while the source is live, so the
-- source must not be put in the destination.
-- ==
-- entry: writes
-- input { [[10i32, 20i32], [30i32, 40i32]] [1i32, 2i32] [0i64, 1i64] }
-- output { [[2i32, 3i32], [30i32, 40i32]] }

-- ==
-- entry: reads
-- input { [[10i32, 20i32], [30i32, 40i32]] [1i32, 2i32] [0i32, 0i32] [1i64, 0i64] }
-- output { [[2i32, 3i32], [30i32, 40i32]] [20i32, 10i32] }

-- ==
-- entry: result
-- input { [0i32, 0i32] [1i32, 2i32] [1i64, 0i64] [5i32, 6i32] 2i32 }
-- output { 44i32 }

entry writes [n] (y: *[2][n]i32) (a: [n]i32) (is: [n]i64) =
  let b = map (+ 1) a
  let y = scatter_2d y (map (\i -> (0, i)) is) a
  let y[0] = b
  in y

entry reads [n] (y: *[2][n]i32) (a: [n]i32) (z: *[n]i32) (is: [n]i64) =
  let b = map (+ 1) a
  let z = scatter z is (map (\i -> y[0, i]) (iota n))
  let y[0] = b
  in (y, z)

-- The WithAcc writes z, which the map fused into it, to memory allocated before
-- the loop.
entry result [n] (w: [n]i32) (a: [n]i32) (is: [n]i64) (c: [2]i32) (k: i32) =
  loop s = 0
  for j < k do
    let b = map (+ j) c
    let (z, vs) = unzip (map (\x -> (replicate 2 (x + j), x + 1)) a)
    let w' = scatter (copy w) is vs
    let z[0] = b
    in s + i32.sum (flatten z) + i32.sum w'
