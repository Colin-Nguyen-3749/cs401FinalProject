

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
let rec unify : (constraints : (Type.ty * Type.ty) list) : (int * Type.ty) list option = 
  match constraints with 
  | _ -> None
  | _ -> Some()


let rec giveTypes (ast : Exp.ast) (typeList : (Exp.ast * Type.ty) list) : (Exp.ast * Type.ty) list =
  match ast with 
  | Base b ->
    begin
    match b with 
    | Var s -> typeList @ [(s, Type.Var)]
    | Int i -> typeList @ [(i, Type.Int)]
    | Bool b' -> typeList @ [(b', Type.Bool)]
    | Unit -> typeList @ [(Unit, Type.Unit)]
    | Nil -> typeList 
    end
  | Unop (u, a) ->
    begin
    match u with 
    | Not -> typeList @ (giveTypes a typeList)
    | Neg -> typeList @ (giveTypes a typeList)
    | Fun s' -> typeList @ (giveTypes a typeList) @ [(s', Type.Fun)]
    | RecFun (st, st') -> typeList @ (giveTypes a typeList) @ [(st, Type.Fun)] @ [(st', Type.Fun)] 
    end
  | BinOp (b, a, a') ->
    begin
    match b with 
    | Sub -> typeList @ (b, Type.Int) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Add -> typeList @ (b, Type.Int) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Mul -> typeList @ (b, Type.Int) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Div -> typeList @ (b, Type.Int) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Eq -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Neq -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Geq -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Leq -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Gt -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Lt -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | And -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList) 
    | Or -> typeList @ (b, Type.Bool) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | App -> typeList @ (giveTypes a typeList) @ (giveTypes a' typeList) @ (giveTypes b typeList)
    | Cons -> typeList @ (b, Type.List) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Pair -> typeList  @ (b, Type.Pair) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | MatchP (s, s') -> typeList @ (giveTypes s typeList) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | Let s -> typeList @ (giveTypes s typeList) @ (giveTypes a typeList) @ (giveTypes a' typeList)
    | LetRec (s, s') -> typeList @ (giveTypes s' typeList) @ (giveTypes a typeList) @ (giveTypes a' typeList) @ (giveTypes s typeList)
    end
  | TrinOp (t, a, a', a'') ->
    match t with 
    | MatchL (s, s') -> typeList @ (giveTypes a typeList) @ (giveTypes a' typeList) @ (giveTypes a'' typeList) 
    | Cond -> typeList @ (giveTypes a typeList) @ (giveTypes a' typeList) @ (giveTypes a'' typeList) 




let rec collectConstraints (typeList : Type.ty list) (constraints : (Type.ty * Type.ty) list): (Type.ty * Type.ty) list
    match typeList with 
    | [] -> constraints
    | x::xs ->
      


(* 
 * infer
 * This function ropes unification into the
 * interpretation process. It takes an ast 
 * representing an expression and gives its type (or
 * else returns None).
 *)
  (* Step 3: Traverse the expression and collect constraints on the variables
  based on how they are used *)
  (* Step 4: Unify the constraints to get a unifier, a mapping from the original type 
  variables to their unified form *)
  (* Step 5: Use the unifier to recover the type of the original expression *)
let infer (ast : Exp.ast) : Type.ty option = 
  (* Step 1: Give every subexpression its own new type variable *)
  (* Step 2: Give every program variable its own new type variable *)
  let typeList = giveTypes ast [] in 
  (* Step 3: Traverse the expression and collect constraints on the variables
  based on how they are used *)
    collectConstraints typeList []