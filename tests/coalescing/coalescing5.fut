-- The kernel computing the values of a scatter is inside a with_acc.
-- ==
-- input { [[1f32, 2f32], [3f32, 4f32]] [1i64, 0i64] }
-- output { [25f32, 5f32] }
-- structure gpu { Manifest 1 }

def main [n] [m] (xss: [n][m]f32) (is: [n]i64) =
  scatter (replicate n 0) is (map (\xs -> loop acc = 0 for x in xs do acc + x * x) xss)
