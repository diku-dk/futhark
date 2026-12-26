-- The row is returned by a branch whose result has existential memory but a
-- fixed offset, so it must not be put in the memory of the first result.
-- ==
-- tags { no_webgpu }
-- input { [1i32, 2i32] [10i32, 20i32] -4i32 }
-- output { [[11i32, 12i32], [21i32, 22i32]] 66i32 }
-- input { [1i32, 2i32] [10i32, 20i32] 7i32 }
-- output { [[12i32, 13i32], [22i32, 23i32]] 66i32 }

def main [n] (a1: [n]i32) (a2: [n]i32) (x: i32) =
  let v4 = map (\p -> map (+ p) a1) a2
  let v11 = map (\r -> if x > 5 then map (+ 1) r else r) v4
  in (v11, i32.sum (flatten v4))
