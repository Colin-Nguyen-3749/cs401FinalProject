(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 3: Evaluator
 * runs a program one step at a time until it becomes a value
 *)

open Exp
open Ast_util

(*
 * step : ast -> ast option
 * does one step of evaluation, None if e is already a value
 * evaluates right to left, except && and || which go left to right and stop early
 * raises Division_by_zero for / 0
 * raises Invalid_argument "compare: functional value" when comparing functions
 *)
let rec step (e : ast) : ast option =
  match e with
  | Base _ -> None
  | UnOp ((Fun _ | RecFun _), _) -> None

  | UnOp (op, a) when not (is_value a) ->
    Option.map (fun a' -> UnOp (op, a')) (step a)
  | UnOp (Not, Base (Bool b)) -> Some (Base (Bool (not b)))
  | UnOp (Neg, Base (Int n)) -> Some (Base (Int (-n)))
  | UnOp _ -> None

  (* && and ||: left side first, stop early if possible *)
  | BinOp ((And | Or) as op, a, b) when not (is_value a) ->
    Option.map (fun a' -> BinOp (op, a', b)) (step a)
  | BinOp (And, Base (Bool true), b) -> Some b
  | BinOp (And, Base (Bool false), _) -> Some (Base (Bool false))
  | BinOp (Or, Base (Bool true), _) -> Some (Base (Bool true))
  | BinOp (Or, Base (Bool false), b) -> Some b

  (* let and match only evaluate the first part before substituting *)
  | BinOp (LetRec (f, x), a, b) -> Some (subst (UnOp (RecFun (f, x), a)) f b)
  | BinOp ((Let _ | MatchP _) as op, a, b) when not (is_value a) ->
    Option.map (fun a' -> BinOp (op, a', b)) (step a)
  | BinOp (Let x, v, b) -> Some (subst v x b)
  | BinOp (MatchP (x, y), BinOp (Pair, v1, v2), b) -> Some (subst2 v1 x v2 y b)

  (* everything else: right side first, then left *)
  | BinOp (op, a, b) when not (is_value b) ->
    Option.map (fun b' -> BinOp (op, a, b')) (step b)
  | BinOp (op, a, b) when not (is_value a) ->
    Option.map (fun a' -> BinOp (op, a', b)) (step a)
  | BinOp (op, v1, v2) -> apply_binop op v1 v2

  | TrinOp (op, a, b, c) when not (is_value a) ->
    Option.map (fun a' -> TrinOp (op, a', b, c)) (step a)
  | TrinOp (Cond, Base (Bool true), b, _) -> Some b
  | TrinOp (Cond, Base (Bool false), _, c) -> Some c
  | TrinOp (MatchL _, Base Nil, b, _) -> Some b
  | TrinOp (MatchL (x, xs), BinOp (Cons, h, t), _, c) -> Some (subst2 h x t xs c)
  | TrinOp _ -> None

(*
 * apply_binop : binOp -> ast -> ast -> ast option
 * does the operation once both sides are values (+, -, =, function calls, etc)
 *)
and apply_binop (op : binOp) (v1 : ast) (v2 : ast) : ast option =
  let cmp f = Some (Base (Bool (f (compare_values v1 v2) 0))) in
  match op, v1, v2 with
  | Add, Base (Int m), Base (Int n) -> Some (Base (Int (m + n)))
  | Sub, Base (Int m), Base (Int n) -> Some (Base (Int (m - n)))
  | Mul, Base (Int m), Base (Int n) -> Some (Base (Int (m * n)))
  | Div, Base (Int _), Base (Int 0) -> raise Division_by_zero
  | Div, Base (Int m), Base (Int n) -> Some (Base (Int (m / n)))
  | Eq, _, _ -> cmp ( = )
  | Neq, _, _ -> cmp ( <> )
  | Geq, _, _ -> cmp ( >= )
  | Leq, _, _ -> cmp ( <= )
  | Gt, _, _ -> cmp ( > )
  | Lt, _, _ -> cmp ( < )
  | App, UnOp (Fun x, body), _ -> Some (subst v2 x body)
  | App, UnOp (RecFun (f, x), body), _ -> Some (subst2 v1 f v2 x body)
  | _ -> None

(*
 * eval : ast -> ast
 * keeps stepping until there are no steps left
 *)
let rec eval (e : ast) : ast =
  match step e with
  | None -> e
  | Some e' -> eval e'
