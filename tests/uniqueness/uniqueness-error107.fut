-- A size expression cannot consume anything.
-- ==
-- error: Consuming "ys" in an expression that may be used as a size

def f (xs: *[]i32) : i64 = length xs

def main (ys: *[]i32) =
  let zs = replicate 3 0i32 :> [f ys]i32
  in (zs, ys)
