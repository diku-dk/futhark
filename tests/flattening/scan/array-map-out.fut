-- An inner scanomap over a nonuniform width whose map result has array
-- elements.
-- ==
-- input { [0, 1, 2] [3, 1, 2] }
-- output { [31, 23, 12] }
-- structure gpu { Replicate 7 /SegMap 9 /SegScan 5 }

def main (ss: []i32) (ys: []i32) =
  #[flattening(only_full)]
  map (\s ->
         let xs = filter (> s) ys
         let (a, b) = unzip (map (\x -> (x, [x, x * 2])) xs)
         in i32.sum (scan (+) 0 a) + i32.sum (flatten (reverse b)))
      ss
