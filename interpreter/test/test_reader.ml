(* CS 401 Final Project - OKml Interpreter
 * Group members: Colin Nguyen, Harrison, Robin, Manu
 *
 * Phase 1 unit tests for Reader.string_of_file
 *)

(* writes text to a temp file, reads it back with the reader *)
let read_back text =
  let path = Filename.temp_file "okml" ".ml" in
  Out_channel.with_open_bin path (fun oc -> output_string oc text);
  let result = Lib.Reader.string_of_file path in
  Sys.remove path;
  result

let () =
  assert (read_back "" = "");
  assert (read_back "1 + 2 * 3" = "1 + 2 * 3");
  assert (read_back "let x = 1 in\nx + 1\n" = "let x = 1 in\nx + 1\n");

  assert (read_back "if true then  1  else  2" =
           "if true then  1  else  2");
  assert (read_back "1 + 2 c" = "1 + 2 c");


  print_endline "PASS reader tests"
