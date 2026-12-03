-- A parametric module defined outside a curried parametric module, and
-- referenced from its body, is applied through the result of a full
-- application. The names of its result must resolve to the definitions of
-- that application.
-- ==
-- input { 41i64 } output { 42i64 }

module G (R: {}) = {
  def f (x: i64) = x + 1
}

module F (A: {}) (B: {}) = {
  module G = G
}

module N = F {} {}
module S = N.G {}
entry main (x: i64) = S.f x
