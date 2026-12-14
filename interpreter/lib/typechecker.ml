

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


let rec giveTypes (ast : Exp.ast) (typeList : Type.ty list) : Type.ty list =
  match ast with 
  | Base b ->
    begin
    match b with 
    | Var s -> 
    | Int i ->
    | Bool b' -> 
    | Unit -> 
    | Nil -> 
    end
  | Unop (u, a) ->
    begin
    match u with 
    | Not -> 
      giveTypes a typeList
    | Neg -> 
      giveTypes a typeList
    | Fun s' -> 
    | RecFun (st, st') ->
    end
  | BinOp (b, a, a') ->
    begin
    match b with 
    | Add -> 
    | Sub -> 
    | Mul ->
    | Div -> 
    | Eq -> 
    | Neq ->
    | Geq -> 
    | Leq -> 
    | Gt -> 
    | Lt -> 
    | And -> 
    | Or -> 
    | App -> 
    | Cons -> 
    | Pair -> 
    | MatchP (s, s') ->
    | Let s -> 
    | LetRec (s, s') ->
    end
  | TrinOp (t, a, a', a'') ->
    match t with 
    | MatchL (s, s') ->
    | Cond ->




(* 
 * infer
 * This function ropes unification into the
 * interpretation process. It takes an ast 
 * representing an expression and gives its type (or
 * else returns None).
 *)
let infer (ast : Exp.ast) : Type.ty option = 
  (* Step 1: Give every subexpression its own new type variable *)
  (* Step 2: Give every program variable its own new type variable *)
  (* Step 3: Traverse the expression and collect constraints on the variables
  based on how they are used *)
  (* Step 4: Unify the constraints to get a unifier, a mapping from the original type 
  variables to their unified form *)
  (* Step 5: Use the unifier to recover the type of the original expression *)
  giveTypes ast []