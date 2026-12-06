-- A reduction of a scan result next to a reduction of the scan's input.
-- ==
-- input { [1,2,3,4] } output { 20 10 }
-- structure { Stream 1 Screma 2 }

def main (xs: []i32) = (i32.sum (scan (+) 0 xs), i32.sum xs)
