-- The read of 'i32.maximum ys' reaches the loop result 'w' only through the
-- loop parameter 'w', which the initial value of 'w' also reaches. It must
-- still be found to reach the loop result, and is then read before the loop.
-- ==
-- input { [1,2] 3 } output { 7 2 }
-- structure gpu {
--   /Index 1
--   GPUBody 0
-- }

entry main (ys: []i32) (s: i32) =
  loop (w, c) = (foldl (\_ _ -> s) 0 ys, 0i32) while c < 2 do (w + i32.maximum ys, c + 1)
