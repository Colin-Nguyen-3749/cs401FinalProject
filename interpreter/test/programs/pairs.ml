let swap = fun p -> match p with (a, b) -> (b, a) in
let p = swap (1 + 2 * 3, not (4 <= 3)) in
match p with (x, y) -> if x && y > 5 then (y - 1, x) else (0, false)
