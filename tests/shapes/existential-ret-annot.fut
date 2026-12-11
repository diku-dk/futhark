-- A size quantified existentially in a return type annotation is
-- unknown to callers, even if the body determines it.
-- ==
-- error: Sizes "k \+ 1" and "m.*" do not match

def mk (k: i64) : ?[m].[m]i64 = iota (k + 1)

entry main (k: i64) : [k + 1]i64 = mk k
