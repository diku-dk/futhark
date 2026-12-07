-- Dimension declarations on entry points can refer to constants.
-- ==
-- tags { no_webgpu }
-- input { [1i64,2i64,3i64] } output { [0i64,1i64] }
-- input { [1i64,2i64] } error: [Ii]nvalid|match
-- input { [1i64,3i64,2i64] } error: [Ii]nvalid|match

def three : i64 = 3
def two : i64 = 2

def main (a: [three]i64) : [two]i64 = iota a[1] :> [two]i64

-- The constant is hidden behind a type abbreviation in a module.
-- ==
-- entry: modconst
-- input { [1i64,2i64,3i64] } output { 3i64 }
-- input { [1i64,2i64] } error: [Ii]nvalid|match

module M : {val n : i64 type t = [n]i64} = {
  def n = 3i64
  type t = [n]i64
}

entry modconst (a: M.t) = length a
