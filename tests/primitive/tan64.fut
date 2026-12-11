-- Does the tan64 function work?
-- ==
-- tags { no_webgpu no_metal }
-- input { [0f64, 0.78539819f64, -0.78539819f64] }
-- output { [0f64, 1f64, -1f64] }

def main = map f64.tan
