-- A reduction whose result is mapped together with a scan result.
-- ==
-- input { [1, 2, 3] [[1, 2, 3], [4, 5, 6], [7, 8, 9]] }
-- output { 55 }
-- structure { Stream 1 }

def main [n] (xs: [n]i32) (yss: [n][n]i32) =
  let r = reduce (map2 (+)) (replicate n 0) yss
  let c = scan (+) 0 xs
  in i32.sum (map2 (+) c r)
