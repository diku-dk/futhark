-- reduce_by_index_2d with addition, differentiating wrt. the destination and
-- the values.
-- ==
-- tags { autodiff }
-- entry: fwd fwd_vec
-- input {
--   [0i64, 1i64, 0i64, 5i64]
--   [2i64, 0i64, 2i64, 0i64]
--   [[1f32, 2f32, 3f32], [4f32, 5f32, 6f32]]
--   [7f32, 8f32, 9f32, 10f32]
-- }
-- output {
--   [[1f32, 0f32, 0f32, 0f32, 0f32, 0f32],
--    [0f32, 1f32, 0f32, 0f32, 0f32, 0f32],
--    [0f32, 0f32, 1f32, 0f32, 0f32, 0f32],
--    [0f32, 0f32, 0f32, 1f32, 0f32, 0f32],
--    [0f32, 0f32, 0f32, 0f32, 1f32, 0f32],
--    [0f32, 0f32, 0f32, 0f32, 0f32, 1f32]]
--   [[0f32, 0f32, 1f32, 0f32, 0f32, 0f32],
--    [0f32, 0f32, 0f32, 1f32, 0f32, 0f32],
--    [0f32, 0f32, 1f32, 0f32, 0f32, 0f32],
--    [0f32, 0f32, 0f32, 0f32, 0f32, 0f32]]
-- }

def f [a] [b] [n] (is: [n]i64) (js: [n]i64) (dest: [a][b]f32, vs: [n]f32) =
  flatten (reduce_by_index_2d (copy dest) (+) 0 (zip is js) vs)

def onehot n i = tabulate n ((== i) >-> f32.bool)

def onehot_2d a b i = tabulate_2d a b (\r c -> f32.bool (r * b + c == i))

entry fwd [a] [b] [n] (is: [n]i64) (js: [n]i64) (dest: [a][b]f32) (vs: [n]f32) =
  ( tabulate (a * b) (\i -> jvp (f is js) (dest, vs) (onehot_2d a b i, replicate n 0))
  , tabulate n (\i -> jvp (f is js) (dest, vs) (onehot_2d a b (-1), onehot n i))
  )

entry fwd_vec [a] [b] [n] (is: [n]i64) (js: [n]i64) (dest: [a][b]f32) (vs: [n]f32) =
  let seeds = tabulate (a * b + n) (\i -> (onehot_2d a b i, onehot n (i - a * b)))
  let tans = jmp (f is js) (dest, vs) seeds
  in (tans[:a * b], tans[a * b:])
