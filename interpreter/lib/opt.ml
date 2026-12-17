open Exp
open Eval

let rec constProp (e : ast) : ast =

    let constProp_h (e : ast) : ast =
        match step(e) with
        | Some(e') -> constProp(e')
        | None -> e
    in
    match e with
    | UnOp(RecFun(_, _), _)
    | BinOp(Div, _, Base(Int(0))) -> e
    | BinOp(b, e1, e2) ->
        begin
            match b with
            | Eq | Neq | Leq | Geq | Gt | Lt ->
                begin
                    match e1, e2 with
                    | UnOp(Fun(_), _), UnOp(Fun(_), _)
                    | UnOp(Fun(_), _), UnOp(RecFun(_, _), _)
                    | UnOp(RecFun(_, _), _), UnOp(Fun(_), _)
                    | UnOp(RecFun(_, _), _), UnOp(RecFun(_, _), _) -> e 
                    | _ -> constProp_h(e)
                end
            | _ -> constProp_h(e)
        end
            
    | _ -> constProp_h(e)