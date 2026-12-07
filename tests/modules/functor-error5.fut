-- A definition in the body of a parametric module may not have an existential
-- size, as no module type can express it.
-- ==
-- error: not visible outside the module

module G (Y: {val m : i64}) = {
  def ys = filter (> 0) (iota Y.m)
}

module A = G {def m = 2i64}
module B = G {def m = 5i64}

entry main = map2 (+) A.ys B.ys
