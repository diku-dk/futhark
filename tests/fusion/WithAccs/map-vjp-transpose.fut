-- Fusion of a SOAC through a transpose into a with_acc, where the SOAC cannot
-- fuse with anything inside the with_acc. The with_acc is inside a map, so the
-- moved SOAC is hoisted back out after every fusion of the enclosing lambda.
-- This can easily result in an infinite loop if we treat the movement of the
-- SOAC as successful fusion.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32, 3f32, 4f32]
--         [[[1f32, 0f32], [0f32, 1f32]], [[1f32, 1f32], [1f32, 1f32]]] }
-- output { [[1f32, 1f32, 0f32, 1f32], [2f32, 2f32, 1f32, 1f32]] }

def f [n] (xs: [n]f32) =
  scan (map2 (+)) [0, 0] (map (\i -> [xs[2 * i], xs[2 * i + 1]]) (iota (n / 2)))

entry main [n] [k] (xs: [n]f32) (dyss: [k][n / 2][2]f32) =
  map (vjp f xs) dyss
