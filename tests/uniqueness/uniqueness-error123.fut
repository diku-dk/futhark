-- A size expression built from a function argument may not consume.
-- ==
-- error: Consuming "xs" in an expression that may be used as a size

def consume (xs: *[]i64) : i64 = xs[0]

def main (xs: *[]i64) =
  let a = iota (consume xs)
  in length a
