-- The per-element adjoints of the product are consumed inside a with_acc,
-- into which fusion moves the map that computes them.
-- ==
-- tags { autodiff }
-- input { [1f32, 2f32, 3f32] 0.5f32 }
-- output { [[2.89453125f32, 1.55859375f32, 1.06640625f32], [5.7890625f32, 3.1171875f32, 2.1328125f32]]
--          [20.26171875f32, 40.5234375f32] }

def f [n] (xs: [n]f32, a: f32) : f32 =
  reduce (*) 1 (map (\x -> loop s = a for _j < 2 do 0.5 * s + a * x) xs)

def main [n] (xs: [n]f32) (a: f32) = mjp f (xs, a) [1, 2] |> unzip
