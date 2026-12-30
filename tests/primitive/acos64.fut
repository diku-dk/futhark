-- Does the acos64 function work?
-- ==
-- tags { no_webgpu no_metal }
-- input { [1f64, 0.5403023f64, -1f64] }
-- output { [0f64, 1f64, 3.1415927f64] }

def main = map f64.acos
