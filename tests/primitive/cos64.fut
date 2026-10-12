-- Does the cos64 function work?
-- ==
-- tags { no_webgpu no_metal }
-- input { [0.0, -1.0, 3.1415927, -3.1415927] }
-- output { [1.0, 0.5403023, -1.0, -1.0] }

def main = map f64.cos
