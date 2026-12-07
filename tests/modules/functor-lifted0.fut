-- A parametric module may define values whose type is a lifted abstract type of
-- its parameter, as long as it is not applied to an existentially sized type.
-- ==
-- input { 1 2 } output { 2 1 }

module type iso = {
  type^ iso 'a 'b
  val iso 'a 'b : (a -> b) -> (b -> a) -> iso a b
  val to 'a 'b : iso a b -> a -> b
}

module iso : iso = {
  type^ iso 'a 'b = {to: a -> b, from: b -> a}
  def iso to from = {to, from}
  def to {from = _, to} = to
}

module G (I: iso) = {
  def swap 'a 'b : I.iso (a, b) (b, a) = I.iso (\(x, y) -> (y, x)) (\(x, y) -> (y, x))
}

module M = G iso

entry main (x: i32) (y: i32) = iso.to M.swap (x, y)
