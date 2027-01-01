-- The simplifier produces a branch that returns the certificates of the index
-- expression. Certificates have no tangent, but forward-mode AD needs one for
-- every branch result.
-- ==
-- tags { autodiff no_webgpu }
-- entry: fwd
-- input { [1f64, 2f64] 3f64 }
-- output { [1f64, 2f64] }
-- input { empty([0]f64) 3f64 }
-- output { empty([0]f64) }

-- ==
-- entry: fwd_vec
-- input { [1f64, 2f64] 3f64 }
-- output { [[1f64, 2f64], [2f64, 4f64]] }

def f [n] (ys: [n]f64) (a: f64) =
  let vs = replicate n 3f64
  in map (\y -> y * a + (if n == 0 then 3 else vs[i64.f64 a % n])) ys

entry fwd [n] (ys: [n]f64) (a: f64) = jvp (f ys) a 1

entry fwd_vec [n] (ys: [n]f64) (a: f64) = jmp (f ys) a [1, 2]
