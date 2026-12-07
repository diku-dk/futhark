-- A non-lifted abstract type may not be refined with a lifted type. Otherwise,
-- 'M.t' would be a function type that can instantiate the non-lifted abstract
-- type of H's parameter, letting H construct an array of functions.
-- ==
-- error: Cannot refine

module type S = {type t val mk : i64 -> t val ap : t -> i64 -> i64}

module M : S with t = i64 -> i64 = {
  type^ t = i64 -> i64
  def mk (n: i64) = \(x: i64) -> x + n
  def ap (f: t) x = f x
}

module H (X: {type t val mk : i64 -> t val ap : t -> i64 -> i64}) = {
  def arr (n: i64) = [X.mk n, X.mk (n + 1)]
  def go (n: i64) = map (\f -> X.ap f 10) (arr n)
}

module A = H M

entry main (n: i64) = A.go n
