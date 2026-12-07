-- Applying a functor must not turn an existential size, arising from a
-- size-lifted type in the argument, into a size parameter of a value. This
-- would let 'A.y' be used at any size.
-- ==
-- error: results in a top-level size

module F (X: {type~ t val mk: i64 -> t}) = {def y = X.mk 3}
module A = F {type~ t = []i64 def mk n = iota n}

def f [n] (_: [n]i64) : i64 = n

entry main = f (A.y : [10]i64)
