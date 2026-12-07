-- As functor-error9.fut, but with a size-lifted type instead of a lifted type.
-- If we do not check this properly, we can sneakily construct an irregular
-- array.
-- ==
-- error: Cannot refine

module M2 : {type~ s val mk : i64 -> s val len : s -> i64} = {
  type~ s = []i64
  def mk n = iota n
  def len (xs: s) = length xs
}

module type T = {type s val mk : i64 -> s val len : s -> i64}

module M : T with s = M2.s = M2

module H (X: {type s val mk : i64 -> s val len : s -> i64}) = {
  def arr (n: i64) = [X.mk n, X.mk (n + 1)]
  def lens (n: i64) = map X.len (arr n)
}

module A = H M

entry main (n: i64) = A.lens n
