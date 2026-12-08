-- f16 array literal. Since f16 is emulated on some targets, this tests an edge
-- case in code generation.
-- ==
-- input { 0i64 } output { [1f16, -2f16, 0.5f16, 65504f16] }

def main (i: i64) : []f16 =
  [1f16, -2f16, 0.5f16, 65504f16] with [i] = 1
