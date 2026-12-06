-- Derivatives of the arctangent family.
-- ==
-- tags { autodiff }

-- ==
-- entry: fwd_f16 rev_f16
-- input { 0.3f16 0.7f16 }
-- output { 0.9174f16 0.2920f16 1.0989f16 1.2069f16 -0.5172f16 0.3842f16 -0.1646f16 }

-- ==
-- entry: fwd_f32 rev_f32
-- input { 0.3f32 0.7f32 }
-- output { 0.917431f32 0.292027f32 1.098901f32 1.206897f32 -0.517241f32 0.384167f32 -0.164643f32 }

-- ==
-- entry: fwd_f64 rev_f64
-- input { 0.3f64 0.7f64 }
-- output { 0.9174311926605504f64 0.2920274185172391f64 1.0989010989010988f64 1.206896551724138f64 -0.5172413793103449f64 0.38416710401491977f64 -0.16464304457782278f64 }

module mk (R: real) = {
  def fwd (x: R.t) (y: R.t) =
    let (zero, one) = (R.i32 0, R.i32 1)
    in ( jvp R.atan x one
       , jvp R.atanpi x one
       , jvp R.atanh x one
       , jvp (\(a, b) -> R.atan2 a b) (x, y) (one, zero)
       , jvp (\(a, b) -> R.atan2 a b) (x, y) (zero, one)
       , jvp (\(a, b) -> R.atan2pi a b) (x, y) (one, zero)
       , jvp (\(a, b) -> R.atan2pi a b) (x, y) (zero, one)
       )

  def rev (x: R.t) (y: R.t) =
    let one = R.i32 1
    let (atan2_x, atan2_y) = vjp (\(a, b) -> R.atan2 a b) (x, y) one
    let (atan2pi_x, atan2pi_y) = vjp (\(a, b) -> R.atan2pi a b) (x, y) one
    in ( vjp R.atan x one
       , vjp R.atanpi x one
       , vjp R.atanh x one
       , atan2_x
       , atan2_y
       , atan2pi_x
       , atan2pi_y
       )
}

module m16 = mk f16
module m32 = mk f32
module m64 = mk f64

entry fwd_f16 = m16.fwd
entry rev_f16 = m16.rev
entry fwd_f32 = m32.fwd
entry rev_f32 = m32.rev
entry fwd_f64 = m64.fwd
entry rev_f64 = m64.rev
