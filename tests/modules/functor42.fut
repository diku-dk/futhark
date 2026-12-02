-- An abstract type created by an anonymous module application in the body of a
-- module function that occurs in the result through a transparent type.
--
-- Based on #2632.
-- ==
-- input {} output { 0i64 1i64 }

module type value = {type t type o val ne : t val obs : t -> o}

module with_obs (M: value) (X: {type o val obs : M.o -> o})
  : value with o = X.o = {
  open M
  type o = X.o
  def obs (x: t) : o = X.obs (M.obs x)
}

module Body (E: value with o = i64) = with_obs E {type o = i64 def obs = id}

module Use (E: value with o = i64) = {
  type t = #Wrap E.t
  def ne : t = #Wrap E.ne
  def obs (x: t) : i64 = match x case #Wrap x -> E.obs x
}

module Wrap (E: value with o = i64) = Use (Body E)
module E1 = {type t = (i64, i64) type o = i64 def ne : t = (0, 1) def obs (x: t) : o = x.0}
module E2 = {type t = bool type o = i64 def ne : t = true def obs (x: t) : o = i64.bool x}
module R1 = Wrap E1
module R2 = Wrap E2
entry main = (R1.obs R1.ne, R2.obs R2.ne)
