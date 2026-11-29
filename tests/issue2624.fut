-- ==
-- entry: test_segscan_scan
-- input { [0,0,0,0,0] }
-- output { true }
-- input { [1,1,1,1,1] }
-- output { false }
-- structure seq-mem { Loop 1 Alloc 0 }

def segscan [n] (arr: [n](i32, bool)) : [n]i32 =
  let combine (v1: i32, f1) (v2: i32, _f2) = (if f1 then v2 else v1, f1)
  let res = scan combine (0, false) arr
  in map (.0) res

def num_eq a b =
  map2 (-) a b
  |> map (== 0i32)
  |> reduce_comm (&&) true

entry test_segscan_scan [n] (xs: [n]i32) =
  let fs = replicate n false
  in segscan (zip xs fs) `num_eq` (scan (+) 0 xs)
