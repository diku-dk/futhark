-- We should not crash on functions like isnan (or isinf for that
-- matter) that have a differentiable domain, but a nondifferentiable
-- codomain, nor on functions like popc whose result type differs from
-- their argument type.

-- ==
-- tags { autodiff }

-- ==
-- entry: fwd
-- input { 1f32 1f32 } output { false }

-- ==
-- entry: rev
-- input { 1f32 true } output { 0f32 }

-- ==
-- entry: fwd_popc
-- input { 3i64 1i64 } output { 0i32 }

-- ==
-- entry: rev_popc
-- input { 3i64 1i32 } output { 0i64 }

entry fwd = jvp f32.isnan
entry rev = vjp f32.isnan
entry fwd_popc = jvp i64.popc
entry rev_popc = vjp i64.popc
