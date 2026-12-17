let rec map f = fun l ->
  match l with
  | [] -> []
  | x :: xs -> f x :: map f xs
in
let double = fun x -> x * 2 in
map double (1 :: 2 :: 3 :: [])
