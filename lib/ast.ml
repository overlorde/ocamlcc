(* ============================================================================
   ast.ml  —  THE DATA MODEL  (read this file FIRST)
   ============================================================================

   The AST ("Abstract Syntax Tree") is the shape every other stage of the
   compiler talks about. The parser PRODUCES values of these types; the build
   pass and the typechecker CONSUME them. So if you understand the types here,
   the rest of the codebase is just "functions that walk these trees".

   "Abstract" means: it keeps the *structure* of the program but throws away
   surface details that don't matter for meaning — parentheses, whitespace,
   the exact spelling of operators, etc. `1 + 2 * 3` and `1 + (2 * 3)` produce
   the SAME tree, because precedence was already resolved during parsing.

   One thing to watch for: two records below (`block`, `func`) have a field
   marked `mutable scope` / `mutable func_scope`. The parser leaves these as
   `None`; a later pass (build.ml) fills them in. This is the single piece of
   "the tree gets decorated in place after parsing" — keep it in mind.
   ============================================================================ *)


(* ---- Types of the language ------------------------------------------------
   The four value types a program can mention. There is deliberately no `void`
   and no function type here — functions are tracked separately (see `func`). *)
type ty =
  | TInt        (* int    *)
  | TBool       (* bool   *)
  | TNumber     (* number — a supertype of int; see typecheck.ml's subtyping *)
  | TChar       (* char   *)

(* Turn a `ty` back into its source spelling. Used everywhere we print a type:
   error messages, the AST dump, the scope dump. Pure formatting, no logic. *)
let string_of_ty = function
  | TInt    -> "int"
  | TBool   -> "bool"
  | TNumber -> "number"
  | TChar   -> "char"


(* ---- Binary operators -----------------------------------------------------
   Every infix operator the language has. Note they're grouped by *intent*
   (the comments), but the type is flat — the typechecker is what decides which
   groups expect ints vs bools and what each returns. The AST doesn't encode
   "this is arithmetic"; it just records "this is Add". *)
type binop =
  | Add | Sub | Mul | Div | Mod          (* arithmetic: int  × int  -> int  *)
  | Lt  | Gt  | Lte | Gte | Eq | Neq     (* comparison: int/== -> bool       *)
  | And | Or                             (* logical:    bool × bool -> bool  *)

let string_of_binop = function
  | Add -> "+"  | Sub -> "-"  | Mul -> "*"  | Div -> "/"  | Mod -> "%"
  | Lt  -> "<"  | Gt  -> ">"  | Lte -> "<=" | Gte -> ">=" | Eq -> "==" | Neq -> "!="
  | And -> "&&" | Or  -> "||"


(* ---- Unary (prefix) operators --------------------------------------------- *)
type unop =
  | Neg          (* -x  arithmetic negation: int -> int  *)
  | Not          (* !x  logical not:        bool -> bool  *)
  | BitNot       (* ~x  bitwise not:         int -> int   *)

let string_of_unop = function
  | Neg -> "-" | Not -> "!" | BitNot -> "~"


(* ---- Expressions ----------------------------------------------------------
   An expression is anything that produces a *value*. This is a recursive type:
   an EBinop contains two more `expr`s, which may themselves be EBinops, and so
   on. That recursion is exactly the "tree" in "syntax tree".

   Read each constructor as "a node of this shape":                            *)
type expr =
  | EInt   of int                 (* 5            — an integer literal         *)
  | EBool  of bool                (* true/false   — a boolean literal         *)
  | EChar  of char                (* 'A'          — a character literal       *)
  | EVar   of string              (* x            — a use of a variable name  *)
  | EBinop of binop * expr * expr (* l <op> r     — note: two child exprs     *)
  | EUnop  of unop  * expr        (* <op> e       — one child expr            *)
  | ECall  of string * expr list  (* f(a, b, c)   — callee name + arg exprs   *)


(* ---- Function parameters ---------------------------------------------------
   A single `int x` in a parameter list: its declared type and its name. *)
type param = { ptype : ty; pname : string }


(* ---- Statements -----------------------------------------------------------
   A statement is something *executed for its effect*, not for a value (the
   opposite of an expression). Note several statements *contain* expressions
   and/or *contain* blocks — the tree keeps nesting.                          *)
type stmt =
  | SLet    of ty * string * expr option  (* int x;  OR  int x = e;  (init optional) *)
  | SAssign of string * expr              (* x = e;                                  *)
  | SReturn of expr option                (* return;  OR  return e;                  *)
  | SIf     of expr * block * block option(* if (c) {..}  [else {..}]  (else optional)*)
  | SWhile  of expr * block               (* while (c) {..}                          *)
  | SExpr   of expr                       (* e;   e.g. a bare function call          *)

(* A block is a `{ ... }` — a sequence of statements PLUS a scope slot.
   `and` ties `block` and `stmt` into one mutually-recursive type group: a stmt
   can contain a block (SIf/SWhile) and a block contains stmts.

   `mutable scope`: parser sets this to None. build.ml later assigns
   `Some <symbol table>` holding the variables visible inside this block. The
   typechecker reads it back. This is the "decorate the tree in place" pattern
   mentioned at the top — the C original did the same with b->data.block.scope. *)
and block = {
  stmts         : stmt list;
  mutable scope : ty Sym_tab.t option;    (* None until build.ml runs *)
}


(* ---- Functions ------------------------------------------------------------
   A whole function definition. `func_scope` is the same decorate-later trick
   as `block.scope`: it holds the params + body-local variables after build.ml.
   (The body block actually SHARES this same scope — see build.ml for why.)   *)
type func = {
  fname              : string;
  ret_ty             : ty;
  params             : param list;
  body               : block;
  mutable func_scope : ty Sym_tab.t option;  (* None until build.ml runs *)
}

(* A whole program is just a list of functions. There is no global-variable
   notion in this language — top level is functions only. *)
type program = func list
