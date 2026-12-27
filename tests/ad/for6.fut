-- Loops whose body results are free variables, constants, or the same
-- variable more than once.
-- ==
-- tags { autodiff }

-- ==
-- entry: free
-- input { 2f32 } output { 5f32 }

entry free (a: f32) =
  vjp (\a -> let t = loop _s = 0.5 for _j < 3 do a in t * t + a) a 1

-- ==
-- entry: free_array
-- input { [1f32, 2f32] 3f32 } output { [0f32, 0f32] 2f32 }

entry free_array [m] (ws: [m]f32) (a: f32) =
  vjp (\(ws, a) -> f32.sum (loop _acc = ws for _i < 2 do replicate m a)) (ws, a) 1

-- ==
-- entry: constant
-- input { 2f32 3f32 } output { 6.75f32 4.5f32 }

entry constant (a: f32) (b: f32) =
  vjp (\(a, b) -> let (x, y) = loop (x, y) = (a, b) for _j < 3 do (1.5, x * y) in x + y) (a, b) 1

-- ==
-- entry: duplicate
-- input { 2f32 } output { 96f32 }

entry duplicate (a: f32) =
  vjp (\a -> let (x, y) = loop (x, y) = (a, a) for _i < 2 do (x * y, x * y) in x + 2 * y) a 1

-- ==
-- entry: duplicate_param
-- input { 2f32 5f32 } output { 4f32 0f32 }

entry duplicate_param (a: f32) (b: f32) =
  vjp (\(a, b) -> let (x, y) = loop (x, y) = (a, b) for _i < 3 do (x, x) in x + 3 * y) (a, b) 1

-- ==
-- entry: vec
-- input { [1f32, 2f32] 3f32 } output { [[0.5f32, 0.5f32], [1f32, 1f32]] [0f32, 0f32] }

entry vec [n] (xs: [n]f32) (a: f32) =
  mjp (\(xs, a) -> loop _st = a for _j < 3 do 0.5 * f32.sum xs) (xs, a) [1, 2] |> unzip
