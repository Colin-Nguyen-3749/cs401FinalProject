(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 4 unit tests for the typechecker
 *)

open Lib
open Lib.Type

(* parses a program and finds its type *)
let parse s = Parser.parse Lexer.tokenize (Lexing.from_string s)
let infer s = Typechecker.infer (parse s)

let () =
  (* unify *)
  assert (Typechecker.unify [ (Var 1, Int) ] = Some [ (1, Int) ]);
  assert (Typechecker.unify [ (Int, Bool) ] = None);
  assert (Typechecker.unify [ (Var 1, List (Var 1)) ] = None);
  (* infer *)
  assert (infer "1 + 2" = Some Int);
  assert (infer "fun x -> x + 1" = Some (Fun (Int, Int)));
  assert (infer "(1, true)" = Some (Pair (Int, Bool)));
  assert (infer "let rec f n = if n = 0 then 1 else n * f (n - 1) in f" = Some (Fun (Int, Int)));
  (* type errors *)
  assert (infer "1 + true" = None);
  assert (infer "let id = fun x -> x in let a = id true in id 2" = None);
  print_endline "PASS typechecker tests"
