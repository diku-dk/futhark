-- A function whose type has an unknown size occurring only in a parameter
-- cannot be generalised, even if the size does not arise from a name going out
-- of scope.
-- ==
-- error: Cannot generalise(.|\n)*Unknown size.*in parameter of "f"

def f (xs: []i32) = \zs -> zip zs (filter (> 0) xs)
