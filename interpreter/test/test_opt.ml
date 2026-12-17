(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 5 unit tests for the optimizer
 *)

open Lib

(* parses and optimizes a program *)
let parse s = Parser.parse Lexer.tokenize (Lexing.from_string s)
let opt s = Opt.constProp (parse s)

let () =
  (* math is worked out *)
  assert (opt "1 + 2 * 3" = parse "7");
  (* let values get substituted *)
  assert (opt "let x = 5 in x + 1" = parse "6");
  (* works inside functions *)
  assert (opt "fun x -> x + 2 * 3" = parse "fun x -> x + 6");
  (* / 0 is left alone *)
  assert (opt "1 / 0" = parse "1 / 0");
  (* recursive functions are not called *)
  assert (opt "let rec f x = f x in f 1" = parse "let rec f x = f x in f 1");
  print_endline "PASS opt tests"
