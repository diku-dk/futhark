-- A value of an abstract type can be passed from one entry point to another.
-- ==
-- entry: get
-- script input { mk 5i32 } output { 5i32 }
-- script input { [mk 5i32][0] } output { 5i32 }

module M : {
  type t
  val mk : i32 -> t
  val get : t -> i32
} = {
  type t = (i32, i32)
  def mk (x: i32) : t = (x, x)
  def get (x: t) = x.0
}

entry mk (x: i32) : M.t = M.mk x

entry get (v: M.t) : i32 = M.get v
