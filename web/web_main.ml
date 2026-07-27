(* ============================================================================
   web_main.ml  —  BROWSER ENTRY POINT
   ============================================================================

   Same pipeline as bin/main.ml, with two differences dictated by the browser:

     - input arrives as a string argument, not a file path
     - every stage writes into a Buffer instead of stdout, and errors are
       formatted into that buffer instead of exiting the process

   js_of_ocaml compiles this to compiler.js; the playground page calls the
   exported `ocamlcc_compile(source)` and shows whatever string comes back. *)

open Ocamlcc
open Js_of_ocaml

(* The playground page reads the first line as a status tag — "OK" or "ERR" —
   and the rest as the display text. Same protocol the ce playground uses, so
   the page-side JS stays interchangeable. *)
let compile src =
  let out = Buffer.create 1024 in
  let failed = ref false in
  let section name = Buffer.add_string out ("=== " ^ name ^ " ===\n") in
  let lexbuf = Lexing.from_string src in
  (try
    let prog = Parser.program Lexer.token lexbuf in

    let func_env = Sym_tab.create () in
    Builtins.register func_env;
    Build.build_program prog func_env;

    section "AST";
    Buffer.add_string out (Ast_print.show_program prog);
    Buffer.add_char out '\n';
    section "Symbol tables (post-build)";
    Buffer.add_string out (Ast_print.dump_scopes prog);
    Buffer.add_char out '\n';

    section "Typecheck";
    (try
      Typecheck.check_program prog func_env;
      Buffer.add_string out "ok\n"
    with Typecheck.Type_error msg ->
      failed := true;
      Buffer.add_string out ("type error: " ^ msg ^ "\n"))
  with
  | Parser.Error ->
      failed := true;
      let pos = Lexing.lexeme_start_p lexbuf in
      Buffer.add_string out
        (Printf.sprintf "parse error at line %d, col %d\n"
           pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1))
  | Lexer.Lex_error msg ->
      failed := true;
      Buffer.add_string out ("lex error: " ^ msg ^ "\n")
  | Failure msg ->
      failed := true;
      Buffer.add_string out ("internal error: " ^ msg ^ "\n"));
  (if !failed then "ERR\n" else "OK\n") ^ Buffer.contents out

(* Hang the entry point off the global object so plain <script> usage works:
   window.ocamlcc_compile("int main() { ... }") -> string *)
let () =
  Js.export "ocamlcc_compile"
    (Js.wrap_callback (fun js_src -> Js.string (compile (Js.to_string js_src))))
