-- Keep assertions even when unrolling loop.
-- ==
-- input { 0i32 } error: x > 0

def main (x: i32) =
  let y = assert (x > 0) 5i32
  in loop acc = y for _i < 1 do acc * x
