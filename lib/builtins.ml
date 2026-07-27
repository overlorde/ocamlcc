(* ============================================================================
   builtins.ml  —  BUILT-IN FUNCTIONS
   ============================================================================

   print_int / print_bool / print_char are available without the user defining
   them. Rather than special-case calls to them in the typechecker, we
   SYNTHESIZE each as an ordinary `Ast.func` record (empty body) and drop it
   into the function environment. The normal call-typing rule in typecheck.ml
   then handles them with zero special cases.

   This used to live in bin/main.ml; it moved here so the web build can reuse
   it without pulling in the CLI. *)

(* Give the synthetic params throwaway names x0, x1, ... — only their TYPES
   matter for checking calls. *)
let make_builtin name ret_ty param_types : Ast.func =
  let params = List.mapi (fun i t ->
    Ast.{ ptype = t; pname = Printf.sprintf "x%d" i }) param_types
  in
  {
    fname      = name;
    ret_ty;
    params;
    body       = { stmts = []; scope = None };   (* no body — never executed *)
    func_scope = None;
  }

(* Register the three built-ins into the global function table. Each returns int
   (a conventional status) and takes the one argument type it prints. *)
let register func_env =
  Sym_tab.add func_env "print_int"
    (make_builtin "print_int"  Ast.TInt [Ast.TInt]);
  Sym_tab.add func_env "print_bool"
    (make_builtin "print_bool" Ast.TInt [Ast.TBool]);
  Sym_tab.add func_env "print_char"
    (make_builtin "print_char" Ast.TInt [Ast.TChar])
