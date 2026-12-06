-- Float literal patterns, and integer literal patterns at a float type.
-- ==
-- input { -1f32 } output { true }
-- input {  1f32 } output { false }
-- input {  2f32 } output { true }
-- input { -3f32 } output { true }

def main (x: f32) =
  match x
  case -1f32 -> true
  case 2 -> true
  case -3 -> true
  case _ -> false
