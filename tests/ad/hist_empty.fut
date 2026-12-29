-- Reverse-mode AD of a histogram with a general operator and no input
-- elements.
-- ==
-- tags { autodiff no_webgpu }
-- input { empty([0]i64) empty([0]f64) [1f64, 2f64, 3f64] }
-- output { empty([0]f64) [1f64, 1f64, 1f64] }

def op (u: f64) (v: f64) = u * v + u + v

entry main (is: []i64) (xs: []f64) (dst: [3]f64) =
  vjp (\(xs, dst) -> f64.sum (reduce_by_index (copy dst) op 0 is xs)) (xs, dst) 1
