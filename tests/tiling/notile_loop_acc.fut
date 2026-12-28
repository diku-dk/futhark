-- A loop whose parameters include an accumulator cannot be tiled.
-- Here the reverse loop of the loop over 'b' carries the adjoint of
-- 'xs' as an accumulator.
-- ==
-- tags { autodiff no_webgpu }
-- input { [1f64, 2f64, 3f64] 2f64 }
-- output { [0f64, 0f64, 24f64] 72f64 }

def f [n] (xs: [n]f64, a: f64) : f64 =
  let v =
    map (\_ ->
           loop b = copy xs
           for i < n do
             b with [i] = f64.maximum (loop c = copy xs for _i < 2 do map (* a) c))
        (iota 2)
  in f64.sum (flatten v)

def main [n] (xs: [n]f64) (a: f64) =
  vjp f (xs, a) 1
