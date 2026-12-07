-- A size in the body of a parametric module may not refer to a value defined in
-- an anonymous module that is passed to a functor, as no module type can refer
-- to it.
-- ==
-- error: not visible outside the module

module F (X: {val n : i64}) = {def xs = iota X.n}

module G (Y: {val m : i64}) = {
  module H = F {def n = Y.m}
  def ys = H.xs
}

module A = G {def m = 2i64}
module B = G {def m = 5i64}

entry main = map2 (+) A.ys B.ys
