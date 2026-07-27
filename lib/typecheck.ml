(* ============================================================================
   typecheck.ml  —  PASS 2: THE TYPE CHECKER  (read this SIXTH)
   ============================================================================

   By now the AST is fully scoped (build.ml ran). This pass verifies the program
   makes TYPE sense: arithmetic operands are ints, conditions are bools, you
   only return a value compatible with the declared return type, every variable
   used is in scope, every call matches its signature, and so on.

   Mental model: each match arm below is one TYPING RULE. The job of
   `check_expr` is to compute "what type does this expression have?" while
   verifying its parts; `check_stmt` verifies statements (which have no type).
   If anything is wrong, it raises `Type_error` and the run aborts.

   The only subtlety in the type system is SUBTYPING: `int` is accepted wherever
   `number` is expected (Int <: Number). Everything funnels through `expect`, so
   that one rule is honored uniformly. *)

open Ast

exception Type_error of string

(* Raise a Type_error with a printf-style formatted message. Lets us write
   `type_err "expected %s" x` instead of building the string by hand. *)
let type_err fmt = Printf.ksprintf (fun s -> raise (Type_error s)) fmt

(* The subtyping relation. `actual` is the type we HAVE; `expected` is what the
   context WANTS. int may stand in for number; otherwise types must be equal.
   This is the single place the int<:number rule lives. *)
let subtype actual expected =
  match actual, expected with
  | TInt, TNumber -> true
  | a, b          -> a = b

(* Assert `actual` fits where `expected` is wanted, or fail with a labeled error.
   `what` is a human tag ("arithmetic lhs", "argument", ...) so the message says
   WHERE the mismatch was. Every type requirement in the checker goes through
   here, which is why subtyping is respected everywhere automatically. *)
let expect actual expected what =
  if not (subtype actual expected) then
    type_err "%s: expected %s, got %s"
      what (string_of_ty expected) (string_of_ty actual)

(* ---- expressions: compute a type, checking sub-parts as we go ----
   `env` = current variable scope; `func_env` = global function table. *)
let rec check_expr (env : ty Sym_tab.t) (func_env : func Sym_tab.t) e : ty =
  match e with
  (* Literals have a fixed type — these are the "axioms" of the system. *)
  | EInt _  -> TInt
  | EChar _ -> TChar
  | EBool _ -> TBool

  (* Variable use: its type is whatever the scope chain says. A miss means the
     name was never declared anywhere visible → unbound variable. *)
  | EVar x ->
      (match Sym_tab.lookup env x with
       | Some t -> t
       | None   -> type_err "unbound variable '%s'" x)

  (* Binary op: type both sides first, THEN apply the rule for this operator
     group. Note how the operator decides both what it REQUIRES of operands and
     what it RETURNS. *)
  | EBinop (op, l, r) ->
      let lt = check_expr env func_env l in
      let rt = check_expr env func_env r in
      (match op with
       | Add | Sub | Mul | Div | Mod ->        (* int × int -> int *)
           expect lt TInt "arithmetic lhs";
           expect rt TInt "arithmetic rhs";
           TInt
       | Lt | Gt | Lte | Gte ->                (* int × int -> bool *)
           expect lt TInt "comparison lhs";
           expect rt TInt "comparison rhs";
           TBool
       | Eq | Neq ->                           (* same type on both sides -> bool *)
           (* Equality has no subtyping slack — exact match required, hence the
              direct `<>` test rather than `expect`. *)
           if lt <> rt then
             type_err "equality: %s vs %s"
               (string_of_ty lt) (string_of_ty rt);
           TBool
       | And | Or ->                           (* bool × bool -> bool *)
           expect lt TBool "logical lhs";
           expect rt TBool "logical rhs";
           TBool)

  (* Unary op: check the operand, return the op's result type. *)
  | EUnop (op, inner) ->
      let t = check_expr env func_env inner in
      (match op with
       | Neg | BitNot ->                        (* int -> int *)
           expect t TInt "unary operand";
           TInt
       | Not ->                                 (* bool -> bool *)
           expect t TBool "logical not";
           TBool)

  (* Call: look up the function (built-ins live in func_env too — see main.ml),
     check arity, then check each argument against the matching parameter type.
     The expression's type is the function's return type. *)
  | ECall (fname, args) ->
      (match Sym_tab.lookup func_env fname with
       | None -> type_err "unknown function '%s'" fname
       | Some f ->
           if List.length args <> List.length f.params then
             type_err "'%s': expected %d arg(s), got %d"
               fname (List.length f.params) (List.length args);
           (* Walk args and params in lockstep; each arg must fit its param. *)
           List.iter2 (fun a p ->
             let at = check_expr env func_env a in
             expect at p.ptype "argument"
           ) args f.params;
           f.ret_ty)

(* ---- statements: verify, but produce no type ----
   `ret_ty` is threaded through so `return e` knows what's expected. *)
let rec check_stmt env func_env ret_ty s =
  match s with
  (* Declaration with an initializer: the init's type must fit the declared
     type. With no initializer there's nothing to check. *)
  | SLet (t, _, init) ->
      Option.iter (fun e ->
        let et = check_expr env func_env e in
        expect et t "initializer"
      ) init

  (* Assignment: the variable must exist; the RHS must fit its type. *)
  | SAssign (x, e) ->
      let lhs = match Sym_tab.lookup env x with
        | Some t -> t
        | None   -> type_err "assign to unbound '%s'" x
      in
      let rhs = check_expr env func_env e in
      expect rhs lhs "assignment"

  (* Return: if a value is given, it must fit the function's return type.
     NOTE: `return;` (no value) is always accepted, even in a function that
     declares a non-trivial return type — there's no "must return a value" /
     definite-return check in this front-end. *)
  | SReturn eo ->
      Option.iter (fun e ->
        let et = check_expr env func_env e in
        expect et ret_ty "return value"
      ) eo

  (* Bare expression statement: just type-check it and discard the type. *)
  | SExpr e ->
      let _ = check_expr env func_env e in ()

  (* if/while: the condition must be bool, then recurse into the body block(s).
     check_block reads back the scope build.ml attached. *)
  | SIf (c, t, eopt) ->
      let ct = check_expr env func_env c in
      expect ct TBool "if condition";
      check_block func_env ret_ty t;
      Option.iter (check_block func_env ret_ty) eopt
  | SWhile (c, b) ->
      let ct = check_expr env func_env c in
      expect ct TBool "while condition";
      check_block func_env ret_ty b

(* Check every statement of a block USING THE BLOCK'S OWN SCOPE. If scope is
   None, build.ml didn't run (or skipped this block) — a compiler bug, not a
   user error, hence `failwith` rather than `Type_error`. *)
and check_block func_env ret_ty (b : block) =
  match b.scope with
  | None     -> failwith "internal: check_block on a block with no scope"
  | Some env -> List.iter (check_stmt env func_env ret_ty) b.stmts

(* Top level: check each function's body against the function's scope and return
   type. Same None-means-internal-bug invariant as check_block. *)
let check_program (prog : program) (func_env : func Sym_tab.t) =
  List.iter (fun f ->
    match f.func_scope with
    | None     -> failwith "internal: check_program on a function with no scope"
    | Some env ->
        List.iter (check_stmt env func_env f.ret_ty) f.body.stmts
  ) prog
