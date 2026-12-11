-- Nothing determines the size of the #foo component.
-- ==
-- error: Ambiguous size

def f (k: i64) : ?[m].(#foo ([m]i64) | #bar i64) = #bar k
