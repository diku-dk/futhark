-- Match statements may be migrated as a whole even if only some scrutinee
-- values reside on device.
-- ==
-- input { [1,2,3] [1] 1 } output { 6 }
-- input { [1,2,3] [2] 1 } output { 0 }
-- structure gpu {
--   /GPUBody 1
--   /GPUBody/Match 1
--   /Index 1
-- }

def main (xs: []i32) (ys: []i32) (k: i32) =
  let a = i32.sum xs
  in match (k, i32.sum ys)
     case (1, 1) -> a
     case _ -> 0
