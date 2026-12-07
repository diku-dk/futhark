-- As lambda-return3.fut, but where the size of the lambda result is the
-- lambda parameter itself.
-- ==
-- input { [1i64,2i64,0i64] } output { [1i64,2i64,0i64] }

def sizes [n] 'a 'b (f: a -> ?[k].[k]b) (as: [n]a) : [n]i64 =
  map (\a -> length (f a)) as

def main (ks: []i64) =
  sizes (\k -> replicate k 0i32) ks
