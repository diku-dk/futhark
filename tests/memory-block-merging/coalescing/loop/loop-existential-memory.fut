-- The row is passed to a loop parameter with existential memory, as its initial
-- value or as the result of the loop body, so it must not be put in the memory
-- of the first result.
-- ==
-- tags { no_webgpu }
-- entry: init
-- input { [1i32, 2i32] [10i32, 20i32] 1i32 }
-- output { [[12i32, 13i32], [22i32, 23i32]] 66i32 }
-- input { [1i32, 2i32] [10i32, 20i32] 0i32 }
-- output { [[11i32, 12i32], [21i32, 22i32]] 66i32 }

-- ==
-- entry: result
-- input { [1i32, 2i32] [10i32, 20i32] 2i32 }
-- output { [[11i32, 12i32], [21i32, 22i32]] [13i32, 23i32] 66i32 }

entry init [n] (a1: [n]i32) (a2: [n]i32) (x: i32) =
  let v4 = map (\p -> map (+ p) a1) a2
  let v11 = map (\r -> loop r' = r for _i < x do map (+ 1) r') v4
  in (v11, i32.sum (flatten v4))

entry result [n] (a1: [n]i32) (a2: [n]i32) (k: i32) =
  let v4 = map (\p -> map (+ p) a1) a2
  let v11 =
    map (\r ->
           loop (r': [n]i32, s) = (map (+ 1) a1, 0)
           for _i < k do
             (r, s + r'[0]))
        v4
  in (map (.0) v11, map (.1) v11, i32.sum (flatten v4))
