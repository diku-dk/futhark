-- Our testing setup does not let us test that tracing works, but we can at
-- least test that it does not crash.
-- ==
-- input { [1f32, 2f32] } output { [1f32, 4f32] }

entry main (xs: []f32) = map (\x -> trace x * x) xs
