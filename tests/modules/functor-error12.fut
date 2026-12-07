-- Renaming the names in the type of a functor application must also rename
-- the existential sizes bound in function return types. Here 'g' gets a size
-- parameter with the same name as the existential size returned by 'h', and
-- renaming only the former used to leave 'h' returning a free size, making
-- 'A.h 2' and 'A.h 5' appear to have the same size.
-- ==
-- error: do not match

module F (X: {type~ t val mk: i64 -> t val len: t -> i64}) = {
  def g (x: X.t) = X.len x
  def h (n: i64) = X.mk n
}

module A = F {type~ t = []i64 def mk n = iota n def len (xs: t) = length xs}

entry main = map2 (+) (A.h 2) (A.h 5)
