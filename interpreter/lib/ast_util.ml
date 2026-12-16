(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 3: helpers
 * shared tools used by eval.ml and opt.ml
 *)

open Exp

(*
 * is_value : ast -> bool
 * true if e is done evaluating (number, bool, (), [], function, or a list/pair of values)
 *)
let rec is_value (e : ast) : bool =
  match e with
  | Base (Var _) -> false
  | Base _ -> true
  | UnOp ((Fun _ | RecFun _), _) -> true
  | BinOp ((Cons | Pair), a, b) -> is_value a && is_value b
  | _ -> false

(*
 * free_vars : ast -> string list
 * the variables used in e that arent defined inside e
 *)
let rec free_vars (e : ast) : string list =
  let minus xs bound = List.filter (fun y -> not (List.mem y bound)) xs in
  match e with
  | Base (Var x) -> [x]
  | Base _ -> []
  | UnOp (Fun x, body) -> minus (free_vars body) [x]
  | UnOp (RecFun (f, x), body) -> minus (free_vars body) [f; x]
  | UnOp ((Not | Neg), a) -> free_vars a
  | BinOp (Let x, a, b) -> free_vars a @ minus (free_vars b) [x]
  | BinOp (LetRec (f, x), a, b) -> minus (free_vars a) [f; x] @ minus (free_vars b) [f]
  | BinOp (MatchP (x, y), a, b) -> free_vars a @ minus (free_vars b) [x; y]
  | BinOp (_, a, b) -> free_vars a @ free_vars b
  | TrinOp (MatchL (x, xs), a, b, c) -> free_vars a @ free_vars b @ minus (free_vars c) [x; xs]
  | TrinOp (Cond, a, b, c) -> free_vars a @ free_vars b @ free_vars c

(*
 * fresh : string -> string list -> string
 * adds ' to x until the name isnt in avoid
 *)
let rec fresh (x : string) (avoid : string list) : string =
  if List.mem x avoid then fresh (x ^ "'") avoid else x

(*
 * subst : ast -> string -> ast -> ast
 * replaces x with v everywhere in e
 * renames variables when needed so names dont get mixed up
 *)
let rec subst (v : ast) (x : string) (e : ast) : ast =
  let fv_v = free_vars v in
  (* rename y if it clashes with a variable in v *)
  let rename y bodies =
    if List.mem y fv_v then
      let avoid = x :: fv_v @ List.concat_map free_vars bodies in
      let y' = fresh y avoid in
      (y', List.map (subst (Base (Var y')) y) bodies)
    else (y, bodies)
  in
  let rename1 y body =
    match rename y [body] with
    | (y', [body']) -> (y', body')
    | _ -> assert false
  in
  let go = subst v x in
  match e with
  | Base (Var y) -> if y = x then v else e
  | Base _ -> e
  | UnOp ((Not | Neg) as op, a) -> UnOp (op, go a)
  | UnOp (Fun y, body) ->
    if y = x then e
    else
      let (y', body') = rename1 y body in
      UnOp (Fun y', go body')
  | UnOp (RecFun (f, y), body) ->
    if f = x || y = x then e
    else
      let (f', body1) = rename1 f body in
      let (y', body2) = rename1 y body1 in
      UnOp (RecFun (f', y'), go body2)
  | BinOp (Let y, a, b) ->
    if y = x then BinOp (Let y, go a, b)
    else
      let (y', b') = rename1 y b in
      BinOp (Let y', go a, go b')
  | BinOp (LetRec (f, y), a, b) ->
    (* f is defined in a and b, y only in a *)
    if f = x then e
    else begin
      match rename f [a; b] with
      | (f', [a1; b1]) ->
        let (y', a2) =
          if y = x then (y, a1)
          else
            let (y', a2) = rename1 y a1 in
            (y', go a2)
        in
        BinOp (LetRec (f', y'), a2, go b1)
      | _ -> assert false
    end
  | BinOp (MatchP (y, z), a, b) ->
    if y = x || z = x then BinOp (MatchP (y, z), go a, b)
    else
      let (y', b1) = rename1 y b in
      let (z', b2) = rename1 z b1 in
      BinOp (MatchP (y', z'), go a, go b2)
  | BinOp (op, a, b) -> BinOp (op, go a, go b)
  | TrinOp (MatchL (y, z), a, b, c) ->
    if y = x || z = x then TrinOp (MatchL (y, z), go a, go b, c)
    else
      let (y', c1) = rename1 y c in
      let (z', c2) = rename1 z c1 in
      TrinOp (MatchL (y', z'), go a, go b, go c2)
  | TrinOp (Cond, a, b, c) -> TrinOp (Cond, go a, go b, go c)

(*
 * subst2 : ast -> string -> ast -> string -> ast -> ast
 * replaces x with v1 and y with v2 at the same time
 *)
let subst2 (v1 : ast) (x : string) (v2 : ast) (y : string) (e : ast) : ast =
  let avoid = x :: y :: free_vars v1 @ free_vars v2 @ free_vars e in
  let x' = fresh x avoid in
  e |> subst (Base (Var x')) x |> subst v2 y |> subst v1 x'

(*
 * compare_values : ast -> ast -> int
 * compares two values like OCaml's compare, left to right
 * raises Invalid_argument "compare: functional value" if it hits a function
 *)
let rec compare_values (a : ast) (b : ast) : int =
  match a, b with
  | UnOp ((Fun _ | RecFun _), _), _ | _, UnOp ((Fun _ | RecFun _), _) ->
    raise (Invalid_argument "compare: functional value")
  | Base (Int m), Base (Int n) -> compare m n
  | Base (Bool m), Base (Bool n) -> compare m n
  | Base Unit, Base Unit -> 0
  | Base Nil, Base Nil -> 0
  | Base Nil, BinOp (Cons, _, _) -> -1
  | BinOp (Cons, _, _), Base Nil -> 1
  | BinOp (Cons, h1, t1), BinOp (Cons, h2, t2)
  | BinOp (Pair, h1, t1), BinOp (Pair, h2, t2) ->
    let c = compare_values h1 h2 in
    if c <> 0 then c else compare_values t1 t2
  | _ -> failwith "compare_values: values of different shapes"
