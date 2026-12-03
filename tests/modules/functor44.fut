-- As functor43.fut, but the inner parametric module uses its parameter, whose
-- names are renamed by each application of the enclosing module.
-- ==
-- input { 41i64 } output { 42i64 }

module G (R: {val g : i64 -> i64}) = {
  def f (x: i64) = R.g x + 1
}

module F (A: {}) (B: {}) = {
  module G = G
}

module N = F {} {}
module S = N.G {def g (x: i64) = x}
entry main (x: i64) = S.f x
