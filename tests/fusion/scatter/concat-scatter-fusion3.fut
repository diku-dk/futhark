-- Neither concat-scatter fusion nor indexing into the concatenation may use an
-- operand of the concatenation that the scatter consumes.
-- ==
-- input { [0i32, 5i32, 1i32, 3i32] 1i32 } output { [1i32, 1i32, 2i32, 4i32] }
-- structure { Replicate 1 Concat 1 }

def main [m] (c1: [m]i32) (k: i32) =
  let v9 = loop b = copy c1 for i < m do b with [i] = b[i] + k
  let v10 = v9 ++ v9
  in scatter (copy v9) (map (\p -> i64.i32 (p & 7)) v10) v10
