-- A type abbreviation in the body of a parametric module may not use a size
-- that is not visible outside the module.
-- ==
-- error: not visible outside the module

module F (X: {val n : i64}) = {
  type v = [X.n]i32
}

module G (Y: {val m : i64}) = {
  module H = F {def n = Y.m}
  type v = H.v
}
