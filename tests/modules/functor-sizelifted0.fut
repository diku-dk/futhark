-- A size-lifted type with an existential size may be passed to a functor when
-- the size only occurs in function parameters in the body.
-- ==
-- input { 4i64 } output { 4i64 }

module F (X: {type~ t val len: t -> i64}) = {
  def g (x: X.t) = X.len x
}

module A = F {type~ t = []i64 def len (xs: t) = length xs}

entry main (n: i64) = A.g (iota n)
