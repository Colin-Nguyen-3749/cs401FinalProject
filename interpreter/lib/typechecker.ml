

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
  match lst with 
  (* | [] -> return a unifier *)
  | x::xs ->
    match x with 
    | (a, b) -> 
      if a == b 
        (* then throw away constraint *)
        (* else replace it everywhere else? *)



(* 
 * inferHelper
 *)
let rec inferHelper (ast : Exp.ast) (constraints : (Type.ty * Type.ty) list) : (Type.ty * Type.ty) list =
  (* Questions
  How do we get a subexpression out of the ast?
  How do we represent this type in the constraints list? 
    Remember, it must match the input for unifer!
   *)
  match ast with
  | Base -> []
  | UnOp -> 

  | BinOp ->
  | TrinOp ->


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