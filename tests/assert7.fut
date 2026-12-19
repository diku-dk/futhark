-- Keep a "dead" reduction result if it is used for an assertion.
-- ==
-- tags { no_webgpu }
-- input { [5,6,7] [1,2,3] }
-- error: a1 \+ a2 < 10

def main (xs: []i32) (ys: []i32) =
  let (_, b) =
    reduce (\(a1, b1) (a2, b2) -> (a1 + a2, assert (a1 + a2 < 10) (b1 + b2)))
           (0, 0)
           (zip xs ys)
  in b
