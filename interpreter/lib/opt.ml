(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 5: Optimizer
 * constant propagation, works out as much as possible before running
 *)

open Exp
open Ast_util

(*
 * is_known : ast -> bool
 * like is_value but variables also count, safe to substitute
 *)
let rec is_known (e : ast) : bool =
  match e with
  | Base _ -> true
  | UnOp ((Fun _ | RecFun _), _) -> true
  | BinOp ((Cons | Pair), a, b) -> is_known a && is_known b
  | _ -> false

(*
 * constProp : ast -> ast
 * simplifies e as much as it safely can, also inside functions
 * never calls recursive functions (could loop)
 * never does / 0 or compares functions (would raise)
 * the result behaves the same as the original
 *)
let rec constProp (e : ast) : ast =
  match e with
  | Base _ -> e

  | UnOp (Not, a) ->
    (match constProp a with
     | Base (Bool b) -> Base (Bool (not b))
     | a' -> UnOp (Not, a'))
  | UnOp (Neg, a) ->
    (match constProp a with
     | Base (Int n) -> Base (Int (-n))
     | a' -> UnOp (Neg, a'))
  | UnOp (((Fun _ | RecFun _) as op), body) -> UnOp (op, constProp body)

  (* && and ||: only the left side decides *)
  | BinOp (And, a, b) ->
    (match constProp a with
     | Base (Bool true) -> constProp b
     | Base (Bool false) -> Base (Bool false)
     | a' -> BinOp (And, a', constProp b))
  | BinOp (Or, a, b) ->
    (match constProp a with
     | Base (Bool true) -> Base (Bool true)
     | Base (Bool false) -> constProp b
     | a' -> BinOp (Or, a', constProp b))

  | BinOp (Let x, a, b) ->
    let a' = constProp a in
    if is_known a' then constProp (subst a' x b)
    else BinOp (Let x, a', constProp b)
  | BinOp (LetRec (f, x), a, b) ->
    BinOp (LetRec (f, x), constProp a, constProp b)
  | BinOp (MatchP (x, y), a, b) ->
    (match constProp a with
     | BinOp (Pair, v1, v2) when is_known v1 && is_known v2 ->
       constProp (subst2 v1 x v2 y b)
     | a' -> BinOp (MatchP (x, y), a', constProp b))

  | BinOp (op, a, b) ->
    let a' = constProp a and b' = constProp b in
    fold_binop op a' b'

  | TrinOp (Cond, a, b, c) ->
    (match constProp a with
     | Base (Bool true) -> constProp b
     | Base (Bool false) -> constProp c
     | a' -> TrinOp (Cond, a', constProp b, constProp c))
  | TrinOp (MatchL (x, xs), a, b, c) ->
    (match constProp a with
     | Base Nil -> constProp b
     | BinOp (Cons, h, t) when is_known h && is_known t ->
       constProp (subst2 h x t xs c)
     | a' -> TrinOp (MatchL (x, xs), a', constProp b, constProp c))

(*
 * fold_binop : binOp -> ast -> ast -> ast
 * does the operation if both sides are known otherwise leaves it
 *)
and fold_binop (op : binOp) (a : ast) (b : ast) : ast =
  let keep = BinOp (op, a, b) in
  match op, a, b with
  | Add, Base (Int m), Base (Int n) -> Base (Int (m + n))
  | Sub, Base (Int m), Base (Int n) -> Base (Int (m - n))
  | Mul, Base (Int m), Base (Int n) -> Base (Int (m * n))
  | Div, Base (Int m), Base (Int n) when n <> 0 -> Base (Int (m / n))
  | (Eq | Neq | Geq | Leq | Gt | Lt), _, _ when is_value a && is_value b ->
    (match compare_values a b with
     | c ->
       let f = match op with
         | Eq -> ( = ) | Neq -> ( <> ) | Geq -> ( >= )
         | Leq -> ( <= ) | Gt -> ( > ) | _ -> ( < )
       in
       Base (Bool (f c 0))
     (* comparing functions raises so leave it *)
     | exception (Invalid_argument _ | Failure _) -> keep)
  (* call non-recursive functions when the argument is known *)
  | App, UnOp (Fun x, body), _ when is_known b -> constProp (subst b x body)
  | _ -> keep
