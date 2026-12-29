-- Reverse-mode AD of a map whose result has a sparse adjoint, and whose
-- input array is also a free variable of the lambda after fusion.
-- ==
-- tags { autodiff }
-- input { [1f32, -2f32, 3f32, 0.5f32, 2f32] }
-- output { [2f32, 0f32, 0f32, 0f32, 1f32] }

def f [n] (xs: [n]f32) = f32.maximum (map2 (*) xs (rotate 1 xs))

entry main [n] (xs: [n]f32) = vjp f xs 1
