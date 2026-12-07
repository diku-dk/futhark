-- As functor-error7.fut, but with a lifted type.
-- ==
-- error: results in a top-level size

module F (X: {type^ t val mk: i64 -> t}) = {def y = X.mk 3}
module A = F {type^ t = []i64 def mk n = iota n}

def f [n] (_: [n]i64) : i64 = n

entry main = f (A.y : [10]i64)
