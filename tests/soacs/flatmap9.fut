-- The sum of segment sizes must not overflow i64.
-- ==
-- compiled input { [4611686018427387904i64, 4611686018427387904i64, 4611686018427387904i64, 4611686018427387909i64] }
-- error: .

def main (ns: []i64) =
  let (_, _, _, D) = flatmap' (\n -> replicate n ()) ns
  in length D
