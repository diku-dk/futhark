-- The most tricky thing here is that one of the arguments is an integer.
-- ==
-- tags { autodiff }

-- ==
-- entry: fwd_f16 fwd_f32 fwd_f64
-- input { 0.75f64 3i32 } output { 8f64 4.158883f64 }

-- ==
-- entry: rev_f16 rev_f32 rev_f64
-- input { 0.75f64 3i32 } output { 8f64 4i32 }

module mk (F: float) = {
  def fwd (x: f64) (y: i32) =
    let x = F.f64 x
    in ( F.to_f64 (jvp (\a -> F.ldexp a y) x (F.i32 1))
       , F.to_f64 (jvp (\b -> F.ldexp x b) y 1)
       )

  def rev (x: f64) (y: i32) =
    let (x', y') = vjp (\(a, b) -> F.ldexp a b) (F.f64 x, y) (F.i32 1)
    in (F.to_f64 x', y')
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
