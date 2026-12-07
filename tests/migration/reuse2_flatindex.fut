-- A statement that reuses memory can be migrated as part of a parent body
-- if none but single elements of the reused memory (updated or aliased) are
-- returned or if the memory source is migrated into the same kernel.
-- ==
-- entry: case_if
-- input { [1i64,2i64,3i64,4i64,42i64] 0i64 } output { [1i64] }
-- input { [7i64,2i64,3i64,4i64,5i64] 0i64 } output { [7i64] }
-- structure gpu {
--   /GPUBody/If/True/FlatIndex 1
-- }

import "intrinsics"

entry case_if (A: *[5]i64) (x: i64) : [1]i64 =
  if A[4] == 42
  then let B = flat_index_2d A 0 2 2 2 1
       in #[unsafe] (opaque B)[0:1, 0] :> [1]i64
  else A[0:1] :> [1]i64
