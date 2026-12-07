-- A statement that reuses memory can be migrated as part of a parent body
-- if none but single elements of the reused memory (updated or aliased) are
-- returned or if the memory source is migrated into the same kernel.
-- ==
-- tags { no_webgpu }
-- entry: case_if
-- input { [42i64,2i64,3i64,4i64,5i64] } output { [43i64] }
-- input { [7i64,3i64,3i64,4i64,5i64] } output { [7i64] }
-- structure gpu {
--   /GPUBody/If/True/Scratch 1
--   /GPUBody/Loop/Scratch 1
-- }

entry case_if (A: *[5]i64) : [1]i64 =
  if A[0] == 42
  then let B = #[sequential] map (+ 1) A
       in #[unsafe] (opaque B)[0:1] :> [1]i64
  else A[0:1] :> [1]i64

-- ==
-- entry: case_for
-- input { [42i64,2i64,3i64,4i64,5i64] } output { [2i64] }
-- input { [7i64,3i64,3i64,4i64,5i64] } output { [4i64] }

entry case_for (A: *[5]i64) : [1]i64 =
  loop A' = A[0:1]
  for i < A[1] do
    let B = [0, 1, 2, 3, A'[0]]
    let C = #[sequential] map (+ i) B
    let idx = i % 5
    in #[unsafe] (opaque C)[idx:idx + 1] :> [1]i64
