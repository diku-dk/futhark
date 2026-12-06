-- Literals in patterns are checked like those in expressions.
-- ==
-- error: (out of bounds.*)

def main (x: i8) = match x case 300 -> 1i32 case _ -> 2
