-- The map also reads its input at an element other than the one it writes, so
-- the result must not be put in the memory of the input.
-- ==
-- input { [1,2,3,4,5,6,7,8] }
-- output { [9,9,9,9,9,9,9,9] }
-- structure gpu-mem { Alloc 1 }
-- structure mc-mem { Alloc 1 }

def main [n] (xs: *[n]i32) : *[n]i32 =
  map2 (+) (reverse xs) xs
