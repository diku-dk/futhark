-- A size in the body of a parametric module may not refer to a local
-- definition, as no module type can refer to it.
-- ==
-- error: not visible outside the module

module G (Y: {val m : i64}) = {
  local def n = Y.m
  def ys = iota n
}

module A = G {def m = 2i64}
module B = G {def m = 5i64}

entry main = map2 (+) A.ys B.ys
