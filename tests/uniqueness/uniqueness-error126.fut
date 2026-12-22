-- A size expression built from a slice bound may not consume.
-- ==
-- error: Consuming "xs" in an expression that may be used as a size

def consume (xs: *[]i64) : i64 = xs[0]

def f (xs: *[]i64) (ys: []i64) = ys[:consume xs]

def main (xs: *[]i64) (ys: []i64) =
  let a = f xs ys
  in length a
