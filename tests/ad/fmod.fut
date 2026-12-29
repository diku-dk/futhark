-- Float % is floored modulo, so its derivative with respect to the divisor is
-- -floor(x / y).
-- ==
-- tags { autodiff }
-- entry: f_jvp f_vjp
-- input { 1.7f32 0.7f32 }
-- output { 1f32 -2f32 }
-- input { -1.7f32 0.7f32 }
-- output { 1f32 3f32 }

def f (x, y) = x % y : f32

entry f_jvp x y =
  ( jvp f (x, y) (1, 0)
  , jvp f (x, y) (0, 1)
  )

entry f_vjp x y =
  vjp f (x, y) 1
