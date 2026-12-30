-- Reverse-mode AD where the adjoints of the operands of a concatenation or an
-- array literal are updated in ways that consume them.
-- ==
-- tags { autodiff }
-- entry: concat_index arraylit_index
-- input { [1f32, 2f32] [3f32, 4f32] }
-- output { [6f32, 4f32] [6f32, 9f32] }

-- ==
-- entry: concat_map
-- input { [1f32, 2f32] [3f32, 4f32] }
-- output { [6f32, 7f32] [8f32, 9f32] }

-- ==
-- entry: concat_map_vec
-- input { [1f32, 2f32] [3f32, 4f32] }
-- output { [[6f32, 7f32], [12f32, 14f32]] [[8f32, 9f32], [16f32, 18f32]] }

-- Here and in arraylit_index, xs and ys are indexed before they are
-- concatenated, so the return sweep updates their adjoints in place after
-- producing them from the adjoint of the concatenation.
entry concat_index [n] (xs: [n]f32) (ys: [n]f32) =
  vjp (\(xs, ys) ->
         let a = xs[0] * ys[1]
         in a + f32.sum (map (\z -> z * z) (xs ++ ys)))
      (xs, ys)
      1

entry arraylit_index [n] (xs: [n]f32) (ys: [n]f32) =
  vjp (\(xs, ys) ->
         let a = xs[0] * ys[1]
         in a + f32.sum (map (\z -> z * z) (flatten [xs, ys])))
      (xs, ys)
      1

def g [n] (xs: [n]f32, ys: [n]f32) : f32 =
  let v = map2 (\i x -> x * ys[(i + 1) % n]) (iota n) xs
  in f32.sum v + f32.sum (map (\z -> z * z) (xs ++ ys))

entry concat_map [n] (xs: [n]f32) (ys: [n]f32) =
  vjp g (xs, ys) 1

entry concat_map_vec [n] (xs: [n]f32) (ys: [n]f32) =
  mjp g (xs, ys) [1, 2] |> unzip
