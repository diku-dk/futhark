-- More than 1024 segments, each reduced by several thread blocks (two, with the
-- grid of 2048 blocks set in the tuning file), so the reduction needs more
-- counters than there are bookkeeping counters.
-- ==
-- random input { [1100][512]i32 } auto output

entry main xss = #[flattening(only_full)] map i32.sum xss
