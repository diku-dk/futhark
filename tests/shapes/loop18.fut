-- A rigid size in a loop parameter ascription is not subject to loop size
-- inference, even when the parameter's initial value has an unknown size and
-- the body returns that initial value.
-- ==
-- input { [1,2,3] } output { [1,2,3] }

def f [m] (r: [m]i32) = (\q -> loop (acc: [m]i32) = q for i < 3 do q) r

entry main (xs: []i32) = f xs
