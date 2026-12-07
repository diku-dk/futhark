-- ==
-- input { 1i32 }

let main (x: i64) = x

entry mat (xss: [][]i32) = xss[0, 0]

module M : {val n : i64 type t = [n]i64} = {
  def n = 3i64
  type t = [n]i64
}

entry abbrev (a: M.t) = length a
