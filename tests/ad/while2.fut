-- Reverse-mode AD of a while-loop that updates its parameter in place.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32, 3f32] }
-- output { [8f32, 1f32, 1f32] }

entry main [n] (xs: [n]f32) =
  vjp (\xs -> f32.sum (loop ys = copy xs while f32.sum ys < 10 do ys with [0] = ys[0] * 2))
      xs
      1
