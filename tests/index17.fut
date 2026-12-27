-- Indexing a reduction result of a Screma that also has map results.
-- ==
-- input { 5i64 1i64 }
-- output { 15i64 [10i64, 20i64, 30i64, 40i64, 50i64] }
-- structure { Screma 2 Index 1 }

def main (n: i64) (i: i64) =
  let xs = iota n
  let ys = (1..<n + 1) :> [n]i64
  let r = reduce (map2 (+)) (replicate 3 0) (map2 (\x y -> [x, y, x + y]) xs ys)
  let m = map2 (\_ y -> y * 10) xs ys
  in (r[i], m)
