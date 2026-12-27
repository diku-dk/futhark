-- The adjoint of an array that is free in a loop is a slice of the adjoint of
-- a concatenation, and so aliases another live adjoint.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32] [3f32] }
-- output { [2f32, 4f32] [33f32] }

def f [n] [m] (xs: [n]f32, ws: [m]f32) : f32 =
  let v = loop b = copy ws for _i < 2 do map2 (*) b ws
  in f32.sum v + f32.sum (map (\x -> x * x) (ws ++ xs))

entry main [n] [m] (xs: [n]f32) (ws: [m]f32) = vjp f (xs, ws) 1
