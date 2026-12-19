-- Keep assertions even when unrolling SOAC.
-- ==
-- input { 0i32 } error: x > 0

def main (x: i32) =
  let b = [x + 3]
  let a = assert (x > 0) b
  in map2 (+) a [x]
