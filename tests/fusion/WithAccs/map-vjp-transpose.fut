-- Fusion of a SOAC through a transpose into a with_acc, where the SOAC cannot
-- fuse with anything inside the with_acc. The with_acc is inside a map, so the
-- moved SOAC is hoisted back out after every fusion of the enclosing lambda.
-- This can easily result in an infinite loop if we treat the movement of the
-- SOAC as successful fusion.
-- ==
-- tags { autodiff }
-- input { [1f64, 2f64, 3f64, 4f64]
--         [[[1f64, 0f64], [0f64, 1f64]], [[1f64, 1f64], [1f64, 1f64]]] }
-- output { [[1f64, 1f64, 0f64, 1f64], [2f64, 2f64, 1f64, 1f64]] }

def f [n] (xs: [n]f64) =
  scan (map2 (+)) [0, 0] (map (\i -> [xs[2 * i], xs[2 * i + 1]]) (iota (n / 2)))

entry main [n] [k] (xs: [n]f64) (dyss: [k][n / 2][2]f64) =
  map (vjp f xs) dyss
