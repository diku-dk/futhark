-- The assertion in the map must not be lost when the indexing is fused with the
-- map, even though the failing element is not the one that is indexed.
-- ==
-- tags { no_opencl no_cuda no_hip no_pyopencl no_webgpu }
-- input { [0i64, 1i64, 2i64] 1i64 }
-- output { 1i64 }
-- input { [0i64, 1i64, 7i64] 0i64 }
-- error: i < 3

entry main [n] (is: [n]i64) (k: i64) =
  let js = map (\i -> assert (i < 3) i) is
  in js[k]
