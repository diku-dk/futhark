-- A size expression built from a let-binding may not consume.
-- ==
-- error: Consuming "xs" in an expression that may be used as a size

def consume (xs: *[]i64) : i64 = xs[0]

def f (xs: *[]i64) = let n = consume xs in iota n

def main (xs: *[]i64) =
  let a = f xs
  in length a
