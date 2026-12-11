-- As existential-ret-annot.fut, but the size is quantified by a type
-- abbreviation.
-- ==
-- error: Sizes "k \+ 1" and "n.*" do not match

type^ t = ?[n].[n]i64

def mk (k: i64) : t = iota (k + 1)

entry main (k: i64) : [k + 1]i64 = mk k
