(* ============================================================================
   main.ml  —  THE CONDUCTOR  (read this LAST)
   ============================================================================

   This is the executable's entry point. It does no compiling itself; it just
   calls each stage of the library in order and prints the results. Reading it
   top-to-bottom is the clearest summary of the whole pipeline:

     read source -> lex+parse -> register built-ins -> build scopes
                 -> dump AST + scopes -> typecheck -> report

   Everything it calls lives in the `Ocamlcc` library (the lib/ folder). *)

open Ocamlcc

(* Slurp an entire file into a string. Nothing compiler-specific — plain I/O. *)
let read_file path =
  let ic = open_in path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

(* A sample program used when no file argument is given, so `dune exec ocamlcc`
   with no args still demonstrates the full pipeline. Note the `number n = x+1`
   line exercises the int<:number subtyping rule. *)
let default_program =
  "int main() {\n\
  \  int x = 5;\n\
  \  number n = x + 1;\n\
  \  if (x > 0) {\n\
  \    char c = 'A';\n\
  \    print_char(c);\n\
  \  } else {\n\
  \    int y = x - 1;\n\
  \    print_int(y);\n\
  \  }\n\
  \  while (x > 0) {\n\
  \    int step = 1;\n\
  \    x = x - step;\n\
  \  }\n\
  \  return 0;\n\
   }\n"

let () =
  (* 1. Get the source: from a file path argument, or the default program. *)
  let src =
    if Array.length Sys.argv > 1 then read_file Sys.argv.(1)
    else default_program
  in

  (* 2. Lex + parse in one shot. `Lexing.from_string` wraps the source in a
     buffer; `Parser.program Lexer.token lexbuf` drives the parser, pulling
     tokens from the lexer on demand. The result is the AST (an Ast.program). *)
  let lexbuf = Lexing.from_string src in
  let prog =
    try Parser.program Lexer.token lexbuf
    with
    (* Parse error: report the position the lexer had reached. This is where the
       line numbers the lexer maintained (Lexing.new_line) pay off. *)
    | Parser.Error ->
        let pos = Lexing.lexeme_start_p lexbuf in
        Printf.eprintf "parse error at line %d, col %d\n"
          pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1);
        exit 1
    | Lexer.Lex_error msg ->
        Printf.eprintf "lex error: %s\n" msg;
        exit 1
  in

  (* 3. Build the global function environment and seed it with the built-ins
     BEFORE build_program adds the user's functions. *)
  let func_env = Sym_tab.create () in
  Builtins.register func_env;

  (* 4. Pass 1: construct all scopes (decorates the AST in place). *)
  Build.build_program prog func_env;

  (* 5. Show the intermediate forms — this is what makes the tool educational. *)
  print_endline "=== Source ===";
  print_string src;
  print_endline "";
  print_endline "=== AST ===";
  print_string (Ast_print.show_program prog);
  print_endline "";
  print_endline "=== Symbol tables (post-build) ===";
  print_string (Ast_print.dump_scopes prog);
  print_endline "";

  (* 6. Pass 2: typecheck. Success prints "ok"; a Type_error prints the message
     and exits non-zero. (Note: failwith "internal: ..." from the checker would
     indicate a compiler bug, not a user error.) *)
  print_endline "=== Typecheck ===";
  try
    Typecheck.check_program prog func_env;
    print_endline "ok"
  with Typecheck.Type_error msg ->
    Printf.printf "type error: %s\n" msg;
    exit 1
