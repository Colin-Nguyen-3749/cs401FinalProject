(* 
 * unify 
 * This function is the one that actually performs the unification. 
 * It takes in a list of pairs of types. Each pair is an 
 * equality constraint that must be dealt with. When unification
 * finishes, it either returns None if unification was unsuccessful, 
 * or else it returns a unifier, a mapping from type variable IDs 
 * to types that represents the result of unification. This
 * returned map is reprented by an association list, a list of pairs 
 * of input-output mappings where more recent mappings for the same 
 * input are given preference.
 *)
(*
let rec unify : (constraints : (Type.ty * Type.ty) list) : (int * Type.ty) list option =
  match constraints with
  | _ -> None
  | _ -> Some()


let rec giveTypes (ast : Exp.ast) (constraints : (Exp.ast * Type.ty) list) : (Exp.ast * Type.ty) list =
  match ast with
  | Base b ->
    match b with
    | Int i -> Type.Int
    | Bool b -> Type.Bool
    | Unit -> Type.Unit
    | Nil -> Type.List
  | UnOp (u, a) ->
    match u with
    | Not -> constraints @ [(giveTypes a constraints, Type.Bool)]
    | Neg -> constraints @ [(giveTypes a constraints, Type.Int)]
    | Fun s -> constraints @ [(giveTypes a constraints, Type.Fun)]
    | RecFun (s, s') -> constraints @ [(giveTypes a constraints, Type.Fun)]
  | BinOp (b, a, a') ->
    match b with
    | Add -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
    | Sub -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
    | Mul -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
    | Div -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
    | Eq -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | Neq -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | Geq -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | Leq -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | Gt -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | Lt -> constraints @ [(giveTypes a constraints, Type.Int)] @ [(giveTypes a' constraints, Type.Int)]
    | And -> constraints @ [(giveTypes a constraints, Type.Bool)] @ [(giveTypes a' constraints, Type.Bool)]
    | Or -> constraints @ [(giveTypes a constraints, Type.Bool)]  [(giveTypes a' constraints, Type.Bool)]
    | App ->
      constraints @ [(giveTypes a constraints, Type.Fun)] @ [(giveTypes a constraints, giveTypes a' constraints)]
    | Cons -> constraints @ [(giveTypes a constraints, Type.List(giveTypes a' constraints))]
    | Pair ->
      constraints @ [(giveTypes a constraints, giveTypes a constraints)] @ [(giveTypes a' constraints, giveTypes a' constraints)]
    | MatchP (s, s') ->
      constraints @ [(giveTypes a constraints, Type.Pair(Type.ty, Type.ty))] @ [(giveTypes a' constraints, Type.ty)]
    | Let -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
    | LetRec -> constraints @ [(giveTypes a constraints, giveTypes a' constraints)]
  | TrinOp (t, a, a', a'') ->
    match t with
    | MatchL (s, s') ->
      constraints @ [(giveTypes a, Type.List(giveTypes a constraints))] @ [(giveTypes a' constraints, giveTypes a'' constraints)]
    | Cond ->
      constraints @ [(giveTypes a constraints, bool)] @ [(giveTypes a' constraints, giveTypes a'' constraints)]

let infer (ast : Exp.ast) : Type.ty option =
  let constraintList = giveTypes ast [] in
  collectConstraints typeList []
*)

let unify (_constraints : (Type.ty * Type.ty) list) : (int * Type.ty) list option =
  None

let infer (_ast : Exp.ast) : Type.ty option =
  None