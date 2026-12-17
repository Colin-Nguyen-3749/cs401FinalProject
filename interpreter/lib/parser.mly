(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 2: Parser
 * takes the tokens from the lexer and builds an AST (see exp.ml)
 * each rule below is one precedence level, lowest at the top, highest at the bottom
 * this follows the precedence table in the assignment
 *)

%{
    open Exp
%}

(* tokens that carry a value *)
%token <int> INT
%token <string> VAR

(* keywords *)
%token LET REC IN FUN ARROW
%token IF THEN ELSE
%token MATCH WITH BAR
%token TRUE FALSE NOT

(* operators *)
%token PLUS MINUS TIMES DIV
%token EQ NEQ GEQ LEQ GT LT
%token AND OR
%token CONS COMMA

(* brackets *)
%token LPAREN RPAREN LBRACKET RBRACKET

%token EOF

%start <ast> parse
%%

(* a program is one expression then end of file *)
let parse :=
    | a=expr; EOF; { a }

(* lowest: let, let rec, fun, if, match *)
let expr :=
    | LET; x=VAR; EQ; a=expr; IN; b=expr; { BinOp (Let x, a, b) }
    (* let f x = e is the same as let f = fun x -> e *)
    | LET; f=VAR; x=VAR; EQ; a=expr; IN; b=expr; { BinOp (Let f, UnOp (Fun x, a), b) }
    | LET; REC; f=VAR; x=VAR; EQ; a=expr; IN; b=expr; { BinOp (LetRec (f, x), a, b) }
    | FUN; x=VAR; ARROW; a=expr; { UnOp (Fun x, a) }
    | IF; a=expr; THEN; b=expr; ELSE; c=expr; { TrinOp (Cond, a, b, c) }
    | MATCH; a=expr; WITH; m=match_body; { m a }
    | a=exp_or; { a }

(* the part after "with", gives back a function that takes the thing being matched *)
let match_body :=
    (* match e with (x, y) -> e *)
    | bar_opt; LPAREN; x=VAR; COMMA; y=VAR; RPAREN; ARROW; b=expr;
        { fun a -> BinOp (MatchP (x, y), a, b) }
    (* match e with [] -> e | x :: xs -> e *)
    | bar_opt; LBRACKET; RBRACKET; ARROW; b=expr;
      BAR; x=VAR; CONS; xs=VAR; ARROW; c=expr;
        { fun a -> TrinOp (MatchL (x, xs), a, b, c) }
    (* same thing with the branches swapped, the AST always puts [] first *)
    | bar_opt; x=VAR; CONS; xs=VAR; ARROW; c=expr;
      BAR; LBRACKET; RBRACKET; ARROW; b=expr;
        { fun a -> TrinOp (MatchL (x, xs), a, b, c) }

(* optional | before the first branch *)
let bar_opt :=
    | { () }
    | BAR; { () }

(* || groups to the right *)
let exp_or :=
    | a=exp_and; OR; b=exp_or; { BinOp (Or, a, b) }
    | a=exp_and; { a }

(* && groups to the right *)
let exp_and :=
    | a=exp_cmp; AND; b=exp_and; { BinOp (And, a, b) }
    | a=exp_cmp; { a }

(* comparisons group to the left *)
let exp_cmp :=
    | a=exp_cmp; EQ; b=exp_cons; { BinOp (Eq, a, b) }
    | a=exp_cmp; NEQ; b=exp_cons; { BinOp (Neq, a, b) }
    | a=exp_cmp; GEQ; b=exp_cons; { BinOp (Geq, a, b) }
    | a=exp_cmp; LEQ; b=exp_cons; { BinOp (Leq, a, b) }
    | a=exp_cmp; GT; b=exp_cons; { BinOp (Gt, a, b) }
    | a=exp_cmp; LT; b=exp_cons; { BinOp (Lt, a, b) }
    | a=exp_cons; { a }

(* :: groups to the right *)
let exp_cons :=
    | a=exp_add; CONS; b=exp_cons; { BinOp (Cons, a, b) }
    | a=exp_add; { a }

(* + and - group to the left *)
let exp_add :=
    | a=exp_add; PLUS; b=exp_mul; { BinOp (Add, a, b) }
    | a=exp_add; MINUS; b=exp_mul; { BinOp (Sub, a, b) }
    | a=exp_mul; { a }

(* * and / group to the left *)
let exp_mul :=
    | a=exp_mul; TIMES; b=exp_neg; { BinOp (Mul, a, b) }
    | a=exp_mul; DIV; b=exp_neg; { BinOp (Div, a, b) }
    | a=exp_neg; { a }

(* negation, -5 becomes the number -5 like in OCaml *)
let exp_neg :=
    | MINUS; a=exp_neg;
        { match a with Base (Int n) -> Base (Int (-n)) | _ -> UnOp (Neg, a) }
    | a=exp_app; { a }

(* highest: function application and not, group to the left *)
let exp_app :=
    | a=exp_app; b=atom; { BinOp (App, a, b) }
    | NOT; a=atom; { UnOp (Not, a) }
    | a=atom; { a }

(* single pieces: variables, numbers, true/false, (), [], (e) and pairs *)
let atom :=
    | x=VAR; { Base (Var x) }
    | n=INT; { Base (Int n) }
    | TRUE; { Base (Bool true) }
    | FALSE; { Base (Bool false) }
    | LPAREN; RPAREN; { Base Unit }
    | LBRACKET; RBRACKET; { Base Nil }
    | LPAREN; a=expr; RPAREN; { a }
    | LPAREN; a=expr; COMMA; b=expr; RPAREN; { BinOp (Pair, a, b) }
