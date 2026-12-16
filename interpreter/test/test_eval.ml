(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 3 unit tests for the evaluator
 *)

open Lib

(* parses and runs a program *)
let parse s = Parser.parse Lexer.tokenize (Lexing.from_string s)
let run s = Eval.eval (parse s)

let () =
  (* math *)
  assert (run "1 + 2 * 3" = parse "7");
  (* functions and let *)
  assert (run "let f = fun x -> x * 2 in f 21" = parse "42");
  (* recursion *)
  assert (run "let rec fact n = if n = 0 then 1 else n * fact (n - 1) in fact 5" = parse "120");
  (* lists *)
  assert (run "match 1 :: 2 :: [] with [] -> 0 | x :: xs -> x" = parse "1");
  (* && stops early so 1 / 0 never runs *)
  assert (run "false && (1 / 0 = 0)" = parse "false");
  (* dividing by 0 raises *)
  assert (try ignore (run "1 / 0"); false with Division_by_zero -> true);
  print_endline "PASS eval tests"
