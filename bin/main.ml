open Lex_project

let read_stdin_all () =
  let buf = Buffer.create 1024 in
  try
    while true do
      let line = input_line stdin in
      Buffer.add_string buf line;
      Buffer.add_char buf '\n'
    done;
    ""
  with End_of_file ->
    Buffer.contents buf

let has_opt_flag () =
  Array.exists (( = ) "-opt") Sys.argv

let () =
  let content = read_stdin_all () in
  let lexbuf = Lexing.from_string content in
  try
    let ast = Parser.comp_unit Lexer.token lexbuf in
    ignore (Semantic.check_comp_unit ast);
    let ast =
      if has_opt_flag () then
        Optimizer.optimize_comp_unit ast
      else
        ast
    in
    Riscv.gen_comp_unit stdout ast;
    flush stdout
  with
  | Lexer.Error msg -> Printf.eprintf "lexical error: %s\n" msg; exit 1
  | Parser.Error -> Printf.eprintf "syntax error\n"; exit 1
  | Semantic.Semantic_error msg -> Printf.eprintf "semantic error: %s\n" msg; exit 1
  | e -> Printf.eprintf "unknown error: %s\n" (Printexc.to_string e); exit 1
