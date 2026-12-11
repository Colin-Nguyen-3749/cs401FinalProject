(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 1: Reader
 * reads the program file you pass in the terminal
 * main.ml sends this text to the lexer and parser
 *)

(*
 * string_of_file : string -> string
 * REQUIRES: path names a readable file
 * ENSURES: string_of_file path |-*-> the full contents of that file
 *
 * takes a file path and returns everything in the file as one string
 * the file always gets closed after reading
 * raises Sys_error if the file doesnt exist
 *)
let string_of_file (path : string) : string =
  In_channel.with_open_bin path In_channel.input_all
