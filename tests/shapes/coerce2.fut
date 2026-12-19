-- ==
-- error: functions cannot be coerced

def main (k: i64) (xs: []i32) =
  let f = \(ys: []i32) -> ys
  let g = f :> ([]i32 -> [k]i32)
  in g xs
