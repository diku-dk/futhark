-- The element is used after the array is updated in place.
-- ==
-- tags { autodiff }
-- entry: fwd_vec fwd_map
-- input { 0i32 [1f32, 2f32, 3f32] }
-- output { [10f32, 2f32, 2f32] }

def f (i: i32) (xs: []f32) =
  let ys = map (* 2) xs
  let y = ys[i]
  in f32.sum (ys with [i] = y * y) + y

entry fwd_vec l (xs: []f32) : []f32 =
  let seeds =
    map (\i -> map (\j -> f32.bool (i == j)) (indices xs)) (indices xs)
  in (jmp2 (f l) xs seeds).1

entry fwd_map l (xs: []f32) : []f32 =
  map (\i -> jvp (f l) xs (map (\j -> f32.bool (i == j)) (indices xs)))
      (indices xs)
