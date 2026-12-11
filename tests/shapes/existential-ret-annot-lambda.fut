-- As existential-ret-annot.fut, but for a lambda.
-- ==
-- error: Sizes "k \+ 1" and ".*" do not match

def mk = \(k: i64) : (?[m].[m]i64) -> iota (k + 1)

entry main (k: i64) : [k + 1]i64 = mk k
