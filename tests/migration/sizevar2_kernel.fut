-- A size used only by a kernel body and the kernel's result type must be made
-- available on host.
-- ==
-- input { [3i64] [1f32, 0.5f32, -1f32] } output { [true, true, false] }
-- structure gpu { GPUBody 0 }

def main (xs: []i64) (ss: []f32) =
  let k = xs[0]
  let bs = map (\s -> loop acc = replicate k (s > 0) for i < k do acc with [i] = s > f32.i64 i) ss
  in map (\b -> b[0]) bs
