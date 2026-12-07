-- As functor-sizelifted0.fut, but the body also has a function returning the
-- size-lifted type. This used to make the result size of 'A.h' free, which
-- crashed the interpreter.
-- ==
-- input { 4i64 } output { 8i64 }

module F (X: {type~ t val mk: i64 -> t val len: t -> i64}) = {
  def g (x: X.t) = X.len x
  def h (n: i64) = X.mk n
}

module A = F {type~ t = []i64 def mk n = iota n def len (xs: t) = length xs}

entry main (n: i64) = A.g (iota n) + length (A.h n)
