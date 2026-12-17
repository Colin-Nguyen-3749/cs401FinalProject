let rec filter p = fun l ->
  match l with
  | x :: xs -> if p x then x :: filter p xs else filter p xs
  | [ ] -> [ ]
in
let rec sum l = match l with [] -> 0 | h :: t -> h + sum t in
sum (filter (fun n -> n / 2 * 2 = n || n < 0) (1 :: 2 :: 3 :: 4 :: -6 :: []))
