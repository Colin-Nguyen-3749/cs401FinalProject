(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 2: Lexer
 * breaks source code into tokens (words and symbols)
 * the tokens are defined in parser.mly
 *)

{
    open Parser
}

(* patterns used below *)
let digit = ['0'-'9']
let nat = digit +
let whitespace = (' ' | '\t' | '\n' | '\r')
(* variable names start with a lowercase letter or _ *)
let ident = ['a'-'z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_' '\'']*

rule tokenize = parse
    (* skip spaces, tabs and newlines *)
    | whitespace { tokenize lexbuf }

    (* keywords, these come before ident so "let" isnt read as a variable *)
    | "let" { LET }
    | "rec" { REC }
    | "in" { IN }
    | "fun" { FUN }
    | "if" { IF }
    | "then" { THEN }
    | "else" { ELSE }
    | "match" { MATCH }
    | "with" { WITH }
    | "true" { TRUE }
    | "false" { FALSE }
    | "not" { NOT }

    (* symbols *)
    | "->" { ARROW }
    | "::" { CONS }
    | "&&" { AND }
    | "||" { OR }
    | "<>" { NEQ }
    | ">=" { GEQ }
    | "<=" { LEQ }
    | "=" { EQ }
    | ">" { GT }
    | "<" { LT }
    | "+" { PLUS }
    | "-" { MINUS }
    | "*" { TIMES }
    | "/" { DIV }
    | "|" { BAR }
    | "," { COMMA }
    | "(" { LPAREN }
    | ")" { RPAREN }
    | "[" { LBRACKET }
    | "]" { RBRACKET }

    (* numbers and variable names *)
    | nat { INT (lexbuf |> Lexing.lexeme |> int_of_string) }
    | ident { VAR (Lexing.lexeme lexbuf) }

    (* end of file, anything else is an error *)
    | eof { EOF }
    | _ as c { failwith ("unexpected character: " ^ (Char.escaped c)) }
