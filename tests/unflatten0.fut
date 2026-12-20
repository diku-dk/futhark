-- ==
-- input { 2i64 2i64 }
-- output { [[0i64, 1i64], [2i64, 3i64]] }
-- input { -2i64 -2i64 }
-- error: Cannot unflatten.*\[-2\]\[-2\]
-- input { 4611686018427387904i64 4i64 }
-- error: \[4611686018427387904\]\[4\]

def main n m = unflatten (iota (n * m))
