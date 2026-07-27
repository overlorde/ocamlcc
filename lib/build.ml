(* ============================================================================
   build.ml  —  PASS 1: SCOPE CONSTRUCTION  (read this FIFTH)
   ============================================================================

   The parser produced an AST, but every `scope` / `func_scope` field in it is
   still `None`. This pass walks the tree and FILLS THOSE IN: it attaches a
   `ty Sym_tab.t` (a name->type table) to every function and every nested
   block, wiring up the parent chain so lexical scoping works.

   Nothing here type-CHECKS anything — it only records "which names are declared
   in which scope". The typechecker (pass 2) then reads these scopes back.

   Two design decisions worth understanding:

   1. FORWARD REFERENCES. We register every function's signature in the global
      `func_env` BEFORE walking any body. So a call to a function defined later
      in the file still resolves. Declaration order doesn't matter.

   2. THE BODY SHARES THE PARAMETER SCOPE. A function's body block does NOT get
      a fresh child scope — it reuses the very same scope that holds the
      parameters. Consequence: `int f(int x) { int x = 5; }` declares `x` twice
      in ONE scope (a duplicate/shadow in the same table), not a nested shadow.
      Nested if/while blocks, by contrast, DO get fresh child scopes. *)

open Ast

(* Entry point. `func_env` is the global table of functions (the caller seeds it
   with the built-ins like print_int first; see main.ml). *)
let rec build_program (prog : program) (func_env : func Sym_tab.t) : unit =
  (* Step 1: register all function signatures up front (the forward-reference
     decision above). After this loop, any name->func lookup will succeed
     regardless of where the function appears in the file. *)
  List.iter (fun f -> Sym_tab.add func_env f.fname f) prog;
  (* Step 2: now build the inner scopes of each function body. *)
  List.iter build_func prog

and build_func (f : func) : unit =
  (* Create the function's scope and put each parameter into it. *)
  let env = Sym_tab.create () in
  List.iter (fun p -> Sym_tab.add env p.pname p.ptype) f.params;
  f.func_scope <- Some env;
  (* The body block points at the SAME `env` — no fresh child (decision #2). *)
  f.body.scope <- Some env;
  (* Walk the body's statements, declaring their locals into `env`. *)
  List.iter (build_stmt env) f.body.stmts

(* Process one statement against the CURRENT scope `env`. *)
and build_stmt (env : ty Sym_tab.t) (s : stmt) : unit =
  match s with
  (* A declaration adds the name to the current scope. Note we ignore the
     initializer expression here — expressions don't declare names, so there's
     nothing to record. (They get type-checked later, in pass 2.) *)
  | SLet (t, x, _) ->
      Sym_tab.add env x t

  (* These statements declare no names, so scope-wise there's nothing to do.
     Their expressions are handled entirely by the typechecker. *)
  | SAssign _ | SReturn _ | SExpr _ ->
      ()

  (* Control-flow bodies are nested blocks → each gets its OWN child scope. *)
  | SIf (_, t, eopt) ->
      build_nested_block env t;                 (* then-branch *)
      Option.iter (build_nested_block env) eopt (* else-branch, if present *)
  | SWhile (_, b) ->
      build_nested_block env b

(* Make a fresh scope whose parent is the enclosing one, attach it to the block,
   then recurse into the block's statements. The `~parent` link is what lets
   inner code see outer variables (Sym_tab.lookup walks up to it). *)
and build_nested_block (parent : ty Sym_tab.t) (b : block) : unit =
  let env = Sym_tab.create ~parent () in
  b.scope <- Some env;
  List.iter (build_stmt env) b.stmts
