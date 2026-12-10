-- A size bound by a let in the body of a higher-order function, which escapes
-- through the body's type, is not free in the function.
-- ==
-- input { [true,false,false,true,false] [1i64,2i64,3i64,4i64,5i64] }
-- output { [6i64, 9i64] }

def segmented_scan [n] 't (op: t -> t -> t) (ne: t) (flags: [n]bool) (as: [n]t) : *[n]t =
  (unzip (scan (\(x_flag, x) (y_flag, y) -> (x_flag || y_flag, if y_flag then y else x `op` y))
               (false, ne)
               (zip flags as))).1

def segmented_reduce [n] 't (op: t -> t -> t) (ne: t) (flags: [n]bool) (as: [n]t) =
  segmented_scan op ne flags as
  |> zip (rotate 1 flags)
  |> filter (.0)
  |> map (.1)

def main (flags: []bool) (as: []i64) = segmented_reduce (+) 0 flags as
