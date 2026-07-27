(* ============================================================================
   ast_print.ml  —  DEBUG PRINTERS  (read this SEVENTH)
   ============================================================================

   This module is not part of compilation logic at all — it exists so main.ml
   can SHOW you the intermediate forms. Two independent printers:

     show_program : program -> string   pretty-prints the AST as an indented tree
     dump_scopes  : program -> string   prints the per-scope variable tables

   Both append into a `Buffer` (a growable string builder) and return the final
   string. Reading these is also a nice way to confirm your mental model of the
   AST types from ast.ml: every constructor there gets a line here. *)

open Ast

(* Indentation helper: n levels deep = 2n spaces. Used to draw the tree shape. *)
let indent n = String.make (n * 2) ' '

(* ---- AST pretty-printer ----
   Each function mirrors a type from ast.ml and recurses into children at
   `depth + 1`, so nesting in the source shows up as indentation in the output. *)

let rec pp_expr buf depth e =
  let pad = indent depth in
  match e with
  | EInt n            -> Printf.bprintf buf "%sIntLit(%d)\n"  pad n
  | EBool b           -> Printf.bprintf buf "%sBoolLit(%b)\n" pad b
  | EChar c           -> Printf.bprintf buf "%sCharLit(%C)\n" pad c
  | EVar x            -> Printf.bprintf buf "%sVarRef(%s)\n"  pad x
  | EBinop (op, l, r) ->
      Printf.bprintf buf "%sBinOp(%s)\n" pad (string_of_binop op);
      pp_expr buf (depth + 1) l;            (* left child, indented one more *)
      pp_expr buf (depth + 1) r             (* right child *)
  | EUnop (op, inner) ->
      Printf.bprintf buf "%sUnOp(%s)\n" pad (string_of_unop op);
      pp_expr buf (depth + 1) inner
  | ECall (f, args) ->
      Printf.bprintf buf "%sCall(%s, %d args)\n" pad f (List.length args);
      List.iter (pp_expr buf (depth + 1)) args

let rec pp_stmt buf depth s =
  let pad = indent depth in
  match s with
  | SLet (t, x, init) ->
      Printf.bprintf buf "%sLet(%s %s)\n" pad (string_of_ty t) x;
      Option.iter (pp_expr buf (depth + 1)) init   (* print initializer if any *)
  | SAssign (x, e) ->
      Printf.bprintf buf "%sAssign(%s)\n" pad x;
      pp_expr buf (depth + 1) e
  | SReturn eo ->
      Printf.bprintf buf "%sReturn\n" pad;
      Option.iter (pp_expr buf (depth + 1)) eo
  | SExpr e ->
      Printf.bprintf buf "%sExprStmt\n" pad;
      pp_expr buf (depth + 1) e
  | SIf (c, t, eopt) ->
      Printf.bprintf buf "%sIf\n" pad;
      pp_expr buf (depth + 1) c;             (* condition *)
      Printf.bprintf buf "%sThen:\n" pad;
      pp_block buf (depth + 1) t;            (* then-block *)
      (match eopt with
       | Some e ->
           Printf.bprintf buf "%sElse:\n" pad;
           pp_block buf (depth + 1) e        (* else-block, if present *)
       | None -> ())
  | SWhile (c, b) ->
      Printf.bprintf buf "%sWhile\n" pad;
      pp_expr buf (depth + 1) c;
      pp_block buf (depth + 1) b

and pp_block buf depth b =
  Printf.bprintf buf "%sBlock\n" (indent depth);
  List.iter (pp_stmt buf (depth + 1)) b.stmts

(* A function header line, then its body block one level in. *)
let pp_func buf f =
  let params_str =
    String.concat ", "
      (List.map (fun p ->
         Printf.sprintf "%s %s" (string_of_ty p.ptype) p.pname) f.params)
  in
  Printf.bprintf buf "Function(%s %s, [%s])\n"
    (string_of_ty f.ret_ty) f.fname params_str;
  pp_block buf 1 f.body

(* Public entry: render the whole program AST to a string. *)
let show_program prog =
  let buf = Buffer.create 256 in
  Buffer.add_string buf "Program\n";
  List.iter (pp_func buf) prog;
  Buffer.contents buf

(* ---- scope dumper ----
   This walks the SAME tree but prints the symbol tables build.ml attached,
   not the AST shape. Handy for seeing exactly which names live in which scope. *)

(* Print one scope's own bindings (Sym_tab.bindings_list doesn't follow parents,
   so each scope shows only what was declared directly in it). *)
let dump_bindings buf pad env =
  let bs = Sym_tab.bindings_list env in
  if bs = [] then
    Printf.bprintf buf "%s(empty)\n" pad
  else
    List.iter (fun (k, t) ->
      Printf.bprintf buf "%s%s : %s\n" pad k (string_of_ty t)
    ) bs

(* Only if/while introduce nested block scopes, so those are the only statements
   that contribute anything to the scope dump; everything else is skipped. *)
let rec dump_scopes_stmt buf depth s =
  match s with
  | SIf (_, t, eopt) ->
      dump_scopes_block buf depth "then" t;
      (match eopt with
       | Some e -> dump_scopes_block buf depth "else" e
       | None -> ())
  | SWhile (_, b) ->
      dump_scopes_block buf depth "while" b
  | _ -> ()

and dump_scopes_block buf depth label b =
  let pad = indent depth in
  Printf.bprintf buf "%s[%s block] scope:\n" pad label;
  (match b.scope with
   | Some env -> dump_bindings buf (indent (depth + 1)) env
   | None     -> Printf.bprintf buf "%s<unset>\n" (indent (depth + 1)));
  List.iter (dump_scopes_stmt buf (depth + 1)) b.stmts

(* A function's scope holds params + body-local declarations (recall the body
   shares the function scope — build.ml). Then recurse for nested block scopes. *)
let dump_scopes_func buf f =
  Printf.bprintf buf "[%s] function scope (params + body locals):\n" f.fname;
  (match f.func_scope with
   | Some env -> dump_bindings buf "  " env
   | None     -> Buffer.add_string buf "  <unset>\n");
  List.iter (dump_scopes_stmt buf 1) f.body.stmts

let dump_scopes prog =
  let buf = Buffer.create 256 in
  List.iter (dump_scopes_func buf) prog;
  Buffer.contents buf
