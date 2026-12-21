-- An array whose byte count does not fit in an i64 fails to allocate, even if
-- its element count fits.
-- ==
-- input { 3i64 } output { 2i64 }
-- compiled input { 2305843009213693952i64 }
-- error: allocate|Binding size

def main (n: i64) =
  let xs = opaque (replicate n 1i64)
  in xs[n - 1] + xs[0]
