-- mjp binds the adjoints of ys and zss in one with_acc.  The accumulator for
-- ys has no operator, while the one for zss has (+).
-- ==
-- tags { autodiff }
-- input { [[1f32, 2f32, 3f32], [4f32, 5f32, 6f32]] [1f32, 2f32] [0.5f32, 1f32, 2f32] }
-- output { [[[1f32, 1f32, 1f32], [1f32, 1f32, 1f32]],
--           [[0.5f32, 0.5f32, 0.5f32], [0.5f32, 0.5f32, 0.5f32]]]
--          [[1f32, 1f32], [0.5f32, 0.5f32]]
--          [[0f32, 0f32, 0f32], [0f32, 0f32, 0f32]] }

def f [n] [m] (zss: [n][m]f32, ys: [n]f32, ws: [m]f32) : f32 =
  let v1 = rotate 2 zss
  let v8 = scatter (copy ys) (map (\_ -> -1) ws) ws
  in f32.sum (flatten v1) + f32.sum v8

entry main [n] [m] (zss: [n][m]f32) (ys: [n]f32) (ws: [m]f32) =
  unzip3 (mjp f (zss, ys, ws) [1, 0.5])
