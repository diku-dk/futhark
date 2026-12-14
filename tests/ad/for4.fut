-- vjp of a loop whose body gathers, mapped over seeds. The return sweep
-- accumulates into a fresh array in each iteration, which double buffering must
-- keep separate from the loop parameter.
-- ==
-- tags { no_webgpu autodiff }
-- input {
--   [1f32, 2f32, 3f32, 1f32, 2f32, 3f32, 1f32, 2f32, 3f32, 1f32, 2f32, 3f32,
--     1f32, 2f32, 3f32, 1f32, 2f32, 3f32, 1f32, 2f32, 3f32, 1f32, 2f32, 3f32,
--     1f32, 2f32, 3f32, 1f32, 2f32, 3f32, 1f32, 2f32]
--   [[1f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32,
--      0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32,
--      0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32],
--    [0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32,
--      0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32,
--      0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 0f32, 1f32]]
-- }
-- output { [5292f32, 1760f32] }

def f [n] (x: [n]f32) : [n]f32 =
  loop y = x for _i < 3 do map2 (*) y (map (+ 1) (rotate 1 y))

def main [n] [k] (x: [n]f32) (dys: [k][n]f32) =
  map (\dy -> f32.sum (vjp f x dy)) dys
