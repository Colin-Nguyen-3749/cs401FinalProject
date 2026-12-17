(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 2 unit tests for the lexer and parser
 *)

open Lib.Exp

(* turns source code into an AST *)
let parse s = Lib.Parser.parse Lib.Lexer.tokenize (Lexing.from_string s)

let () =
  (* * before + *)
  assert (parse "1 + 2 * 3" = BinOp (Add, Base (Int 1), BinOp (Mul, Base (Int 2), Base (Int 3))));
  (* let and function application *)
  assert (parse "let x = 1 in f x" =
          BinOp (Let "x", Base (Int 1), BinOp (App, Base (Var "f"), Base (Var "x"))));
  (* functions *)
  assert (parse "fun x -> x" = UnOp (Fun "x", Base (Var "x")));
  (* lists and pairs *)
  assert (parse "(1, 2 :: [])" = BinOp (Pair, Base (Int 1), BinOp (Cons, Base (Int 2), Base Nil)));
  (* list match, branches in either order give the same AST *)
  assert (parse "match l with [] -> 0 | x :: xs -> x" = parse "match l with x :: xs -> x | [] -> 0");
  (* bad code is rejected *)
  assert (try ignore (parse "[1; 2]"); false with _ -> true);
 

   assert (parse "10 - 3 - 2" =
           BinOp (Sub, BinOp (Sub, Base (Int 10), Base (Int 3)), Base (Int 2)));
   assert (parse "1 < 2 && false || true" =
           BinOp (Or,
             BinOp (And, BinOp (Lt, Base (Int 1), Base (Int 2)), Base (Bool false)),
             Base (Bool true)));
   assert (parse "not true" = UnOp (Not, Base (Bool true)));
   assert (parse "let rec f x = f x in f 1" =
           BinOp (LetRec ("f", "x"),
             BinOp (App, Base (Var "f"), Base (Var "x")),
             BinOp (App, Base (Var "f"), Base (Int 1))));
   assert (parse "if true then 5 else 10" =
           TrinOp (Cond, Base (Bool true), Base (Int 5), Base (Int 10)));
   assert (parse "match p with (a, b) -> x" =
           BinOp (MatchP ("a", "b"), Base (Var "p"), Base (Var "x")));
   assert (parse "f x y" =
           BinOp (App, BinOp (App, Base (Var "f"), Base (Var "x")), Base (Var "y")));

  print_endline "PASS parser tests"
