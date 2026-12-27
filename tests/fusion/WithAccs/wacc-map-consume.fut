-- Fusion of a map into the with_acc before it, where the map consumes a
-- non-accumulator result of the with_acc that nothing else uses, so the
-- with_acc must not return it. Vector-mode AD produces the consuming map.
-- ==
-- tags { autodiff no_webgpu }
-- input { [0i64, 1i64, 0i64] [1f32, 3f32, 2f32] [0f32, 5f32] 2f32 }
-- output { [[2f32, 6f32, 5f32], [2f32, 6f32, 6f32]]
--          [[0f32, 1f32], [0f32, 2f32]]
--          [14f32, 14f32] }

def f [n] [m] (is: [n]i64) (ys: [n]f32, ws: [m]f32, a: f32) : (f32, [n]f32) =
  let v = reduce_by_index (copy ws) f32.max (-f32.inf) is ys
  in (f32.sum v, map (* a) ys)

entry main [n] [m] (is: [n]i64) (ys: [n]f32) (ws: [m]f32) (a: f32) =
  mjp (f is) (ys, ws, a) [(1, ys), (2, ys)] |> unzip3
