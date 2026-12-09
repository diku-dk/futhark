-- Conversions from floats to integers are piecewise constant, so their
-- derivative is zero.  f64.trunc is defined with such a conversion.
-- ==
-- tags { autodiff }
-- entry: fwd rev
-- input { 1.5f64 } output { 0f64 0f64 0f64 0f64 }

def utrunc (x: f64) = f64.u64 (u64.f64 x)

entry fwd (x: f64) =
  (jvp f64.trunc x 0.5, jvp f64.trunc x 1, jvp f64.trunc x 2.7, jvp utrunc x 2.7)

entry rev (x: f64) =
  (vjp f64.trunc x 0.5, vjp f64.trunc x 1, vjp f64.trunc x 2.7, vjp utrunc x 2.7)
