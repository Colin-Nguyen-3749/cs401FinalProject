(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 4: Typechecker
 * figures out the type of a program, or None if it has a type error
 *)

open Type

(*
 * occurs : int -> ty -> bool
 * true if type variable n shows up inside t
 *)
let rec occurs (n : int) (t : ty) : bool =
  match t with
  | Var m -> n = m
  | List t' -> occurs n t'
  | Pair (a, b) | Fun (a, b) -> occurs n a || occurs n b
  | Int | Bool | Unit -> false

(*
 * replace : int -> ty -> ty -> ty
 * replaces type variable n with s everywhere in t
 *)
let rec replace (n : int) (s : ty) (t : ty) : ty =
  match t with
  | Var m -> if n = m then s else t
  | List t' -> List (replace n s t')
  | Pair (a, b) -> Pair (replace n s a, replace n s b)
  | Fun (a, b) -> Fun (replace n s a, replace n s b)
  | Int | Bool | Unit -> t

(*
 * unify : (ty * ty) list -> (int * ty) list option
 * takes a list of "these two types must be equal" rules
 * returns what each type variable has to be, or None if the rules cant all work
 *)
let unify (constraints : (ty * ty) list) : (int * ty) list option =
  let rec go cs unifier =
    match cs with
    | [] -> Some unifier
    (* both sides already equal, drop it *)
    | (a, b) :: rest when a = b -> go rest unifier
    (* variable = type: fail if the variable is inside the type, else replace it everywhere *)
    | (Var n, t) :: rest | (t, Var n) :: rest ->
      if occurs n t then None
      else
        let r = replace n t in
        let rest' = List.map (fun (x, y) -> (r x, r y)) rest in
        let unifier' = (n, t) :: List.map (fun (m, u) -> (m, r u)) unifier in
        go rest' unifier'
    (* same kind of type on both sides: match up the parts *)
    | (List a, List b) :: rest -> go ((a, b) :: rest) unifier
    | (Pair (a1, a2), Pair (b1, b2)) :: rest
    | (Fun (a1, a2), Fun (b1, b2)) :: rest -> go ((a1, b1) :: (a2, b2) :: rest) unifier
    (* different kinds of types, like int = bool *)
    | _ -> None
  in
  go constraints []

exception Unbound_variable of string

(*
 * infer : Exp.ast -> ty option
 * gives the type of the program, or None if it doesnt typecheck
 *)
let infer (ast : Exp.ast) : ty option =
  let counter = ref 0 in
  let fresh () = incr counter; Var !counter in
  let constraints = ref [] in
  let ( === ) a b = constraints := (a, b) :: !constraints in

  (* steps 1-3: give everything a type variable and collect the rules *)
  let rec gen (env : (string * ty) list) (e : Exp.ast) : ty =
    let t = fresh () in
    begin match e with
      | Base (Var x) ->
        (match List.assoc_opt x env with
         | Some tx -> t === tx
         | None -> raise (Unbound_variable x))
      | Base (Int _) -> t === Int
      | Base (Bool _) -> t === Bool
      | Base Unit -> t === Unit
      | Base Nil -> t === List (fresh ())

      | UnOp (Not, a) -> gen env a === Bool; t === Bool
      | UnOp (Neg, a) -> gen env a === Int; t === Int
      | UnOp (Fun x, body) ->
        let tx = fresh () in
        t === Fun (tx, gen ((x, tx) :: env) body)
      | UnOp (RecFun (f, x), body) ->
        let tx = fresh () and tr = fresh () in
        let tf = Fun (tx, tr) in
        gen ((x, tx) :: (f, tf) :: env) body === tr;
        t === tf

      | BinOp ((Add | Sub | Mul | Div), a, b) ->
        gen env a === Int; gen env b === Int; t === Int
      (* both sides of a comparison must be the same type *)
      | BinOp ((Eq | Neq | Geq | Leq | Gt | Lt), a, b) ->
        gen env a === gen env b; t === Bool
      | BinOp ((And | Or), a, b) ->
        gen env a === Bool; gen env b === Bool; t === Bool
      | BinOp (App, a, b) ->
        let ta = gen env a in
        ta === Fun (gen env b, t)
      | BinOp (Cons, a, b) ->
        let ta = gen env a in
        let tb = gen env b in
        tb === List ta; t === tb
      | BinOp (Pair, a, b) ->
        let ta = gen env a in
        t === Pair (ta, gen env b)
      | BinOp (MatchP (x, y), a, b) ->
        let tx = fresh () and ty = fresh () in
        gen env a === Pair (tx, ty);
        t === gen ((x, tx) :: (y, ty) :: env) b
      | BinOp (Let x, a, b) ->
        (* no polymorphism, x keeps exactly the type of a *)
        let ta = gen env a in
        t === gen ((x, ta) :: env) b
      | BinOp (LetRec (f, x), a, b) ->
        let tx = fresh () and tr = fresh () in
        let tf = Fun (tx, tr) in
        gen ((x, tx) :: (f, tf) :: env) a === tr;
        t === gen ((f, tf) :: env) b

      | TrinOp (Cond, a, b, c) ->
        gen env a === Bool; gen env b === t; gen env c === t
      | TrinOp (MatchL (x, xs), a, b, c) ->
        let tx = fresh () in
        gen env a === List tx;
        gen env b === t;
        gen ((x, tx) :: (xs, List tx) :: env) c === t
    end;
    t
  in

  match gen [] ast with
  | exception Unbound_variable _ -> None
  | t ->
    (* step 4: unify the rules *)
    match unify (List.rev !constraints) with
    | None -> None
    | Some unifier ->
      (* step 5: fill in the final type *)
      let rec resolve t =
        match t with
        | Var n ->
          (match List.assoc_opt n unifier with
           | Some t' when t' <> t -> resolve t'
           | _ -> t)
        | List a -> List (resolve a)
        | Pair (a, b) -> Pair (resolve a, resolve b)
        | Fun (a, b) -> Fun (resolve a, resolve b)
        | Int | Bool | Unit -> t
      in
      Some (resolve t)
