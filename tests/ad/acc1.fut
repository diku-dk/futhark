-- Reverse-mode AD of a loop with an accumulator parameter, both for an
-- accumulator with an operator and for one that overwrites.
import "../accs/intrinsics"

-- ==
-- tags { autodiff }
-- entry: with_op
-- input { [1f32, 2f32, 3f32, 4f32] [0i64, 2i64, 1i64, 7i64] [0.5f32, 1f32, 2f32, 3f32] }
-- output { [8f32, 28f32, 18f32, 8f32] [48f32, 108f32, 168f32, 0f32] }

-- ==
-- entry: overwrite
-- input { [1f32, 2f32, 3f32, 4f32] [0i64, 2i64, 1i64, 7i64] [0.5f32, 1f32, 2f32, 3f32] }
-- output { [0f32, 0f32, 0f32, 8f32] [9f32, 18f32, 36f32, 0f32] }

def upd (acc: *acc ([]f32)) (i: i64, x: f32) : acc ([]f32) =
  loop acc = acc for j < 3 do write acc i (x * f32.i64 (j + 1))

def sq [n] (ys: [n]f32) = f32.sum (map (\y -> y * y) ys)

entry with_op [n] (dst: [n]f32) (is: [n]i64) (xs: [n]f32) =
  vjp (\(dst, xs) -> sq (reduce_by_index_stream (copy dst) (+) 0 upd (zip is xs))) (dst, xs) 1

entry overwrite [n] (dst: [n]f32) (is: [n]i64) (xs: [n]f32) =
  vjp (\(dst, xs) -> sq (scatter_stream (copy dst) upd (zip is xs))) (dst, xs) 1
