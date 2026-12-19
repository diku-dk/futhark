-- When reduplicating map outputs, we should make take the union of their
-- certificates.
-- ==
-- tags { no_webgpu }
-- input { [1, -2, 3] }
-- error: x > 0
-- structure { Screma/BinOp 1 }

def main (xs: []i32) =
  unzip (map (\x -> (x + 1, assert (x > 0) (x + 1))) xs)
