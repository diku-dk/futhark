-- A size expression built from an operator section argument may not consume.
-- ==
-- error: Consuming "xs" in an expression that may be used as a size

def consume (xs: *[]i64) : i64 = xs[0]

def (<+>) (k: i64) (x: i64) : [k]i64 = replicate k x

def main (xs: *[]i64) =
  let a = (consume xs <+>) 0
  in length a
