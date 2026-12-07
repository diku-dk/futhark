-- Matching a parametric module against a parametric module type must not turn
-- an existential size, arising from a size-lifted type in the parameter of the
-- module type, into a size parameter of a value in the body. This would let
-- 'y' match '[n]i64' although its size is 3.
-- ==
-- error: results in a top-level size

module F (X: {type~ t val mk: i64 -> t}) = {def n = 10i64 def y = X.mk 3}

module G : (X: {type~ t = []i64 val mk: i64 -> t}) -> {val n : i64 val y : [n]i64} = F

module A = G {type~ t = []i64 def mk k = iota k}

entry main = A.y
