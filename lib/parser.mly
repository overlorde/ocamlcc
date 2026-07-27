/* ============================================================================
   parser.mly  —  TOKENS -> AST  (read this FOURTH)
   ============================================================================

   This is a menhir grammar file (.mly). `dune` runs menhir on it to GENERATE
   an OCaml module `Parser` exposing the entry function `program` plus the token
   TYPE (the constructors KW_INT, IDENT, ... that the lexer returns).

   A parser's job: take the flat token stream and recover the nested tree
   structure (the AST from ast.ml). It also resolves ambiguities like operator
   precedence ("does * bind tighter than +?") so the tree is unambiguous.

   How to read a menhir file:
     - %token        declares the token names (and which carry a payload).
     - %left/%nonassoc lines declare operator precedence & associativity.
     - rules are `name: | pattern { ocaml action } | pattern { action }`.
       The action's value (in { }) is what that rule PRODUCES — here, AST nodes.
   ============================================================================ */

%{
(* OCaml header, copied verbatim into the generated parser. We open Ast so the
   actions below can build EInt, SLet, etc. directly. *)
open Ast
%}

/* ---- Token declarations ----
   Tokens WITH a payload carry their OCaml type in <...>; the lexer attached the
   value (e.g. INT_LIT 5). Tokens without <...> are pure markers. */
%token <int>    INT_LIT
%token <char>   CHAR_LIT
%token <string> IDENT
%token KW_INT KW_BOOL KW_NUMBER KW_CHAR
%token KW_RETURN KW_IF KW_ELSE KW_WHILE KW_TRUE KW_FALSE
%token PLUS MINUS STAR SLASH PERCENT
%token LT GT LTE GTE EQEQ NEQ
%token ANDAND OROR BANG TILDE
%token EQ SEMI COMMA
%token LPAREN RPAREN LBRACE RBRACE
%token EOF

/* ---- Precedence & associativity (THE important part) ----
   These lines are listed from LOWEST precedence (top) to HIGHEST (bottom).
   They tell menhir how to resolve shift/reduce conflicts in the `expr` rule
   below, which is written ambiguously on purpose (e1 PLUS e2, etc.).

   The two %nonassoc lines at the top are the classic "dangling else" fix, not
   an operator: NO_ELSE is a fake token given LOWER precedence than KW_ELSE, so
   when the parser sees `if (..) {..} . else`, an `else` present prefers to bind
   (shift) rather than close the if without one. See the `stmt` rules. */
%nonassoc NO_ELSE
%nonassoc KW_ELSE

%left OROR                       /* a || b || c  groups as (a || b) || c       */
%left ANDAND
%left EQEQ NEQ
%left LT GT LTE GTE
%left PLUS MINUS                 /* + and - share a level, left-associative    */
%left STAR SLASH PERCENT         /* higher than +/-, so * binds tighter        */
%nonassoc UMINUS UNOT UBITNOT    /* highest: unary prefix ops (see %prec below) */

/* The grammar's start symbol and the type it produces. */
%start <Ast.program> program

%%

/* ---- Grammar rules ---- */

/* A program is zero or more functions, then end-of-file. `list(func)` is a
   menhir built-in meaning "a possibly-empty sequence of func". Result: the
   func list, which IS our Ast.program. */
program:
  | fs=list(func) EOF { fs }

/* A function: return-type name ( params ) block.
   `separated_list(COMMA, param)` = comma-separated, possibly empty.
   func_scope starts None — build.ml fills it later. */
func:
  | rt=ty fn=IDENT LPAREN ps=separated_list(COMMA, param) RPAREN b=block
    { { fname = fn; ret_ty = rt; params = ps; body = b; func_scope = None } }

param:
  | t=ty x=IDENT { { ptype = t; pname = x } }

/* A type keyword maps to the corresponding Ast.ty constructor. */
ty:
  | KW_INT    { TInt }
  | KW_BOOL   { TBool }
  | KW_NUMBER { TNumber }
  | KW_CHAR   { TChar }

/* A block is { statements }. scope starts None — build.ml fills it later. */
block:
  | LBRACE ss=list(stmt) RBRACE { { stmts = ss; scope = None } }

/* Statements. Each alternative is one statement form → one Ast.stmt node. */
stmt:
  | t=ty x=IDENT SEMI                       { SLet (t, x, None) }      /* int x;       */
  | t=ty x=IDENT EQ e=expr SEMI             { SLet (t, x, Some e) }    /* int x = e;   */
  | x=IDENT EQ e=expr SEMI                  { SAssign (x, e) }         /* x = e;       */
  | KW_RETURN SEMI                          { SReturn None }           /* return;      */
  | KW_RETURN e=expr SEMI                   { SReturn (Some e) }       /* return e;    */

  /* if WITHOUT else. `%prec NO_ELSE` tags this rule with the low-precedence
     marker so that, when an `else` IS available, the parser prefers the rule
     below instead of closing the if here. This is the dangling-else resolution. */
  | KW_IF LPAREN c=expr RPAREN t=block      %prec NO_ELSE
    { SIf (c, t, None) }

  /* if WITH else. */
  | KW_IF LPAREN c=expr RPAREN t=block KW_ELSE e=block
    { SIf (c, t, Some e) }

  | KW_WHILE LPAREN c=expr RPAREN b=block   { SWhile (c, b) }
  | e=expr SEMI                             { SExpr e }                /* e;  e.g. f(); */

/* Expressions. This rule is intentionally AMBIGUOUS (e.g. `expr PLUS expr` says
   nothing about grouping); the %left/%nonassoc table above is what makes it
   unambiguous. So `1 + 2 * 3` parses as `1 + (2 * 3)` because STAR outranks
   PLUS, and the resulting tree already encodes that — no parens needed later. */
expr:
  | n=INT_LIT                       { EInt n }
  | c=CHAR_LIT                      { EChar c }
  | KW_TRUE                         { EBool true }
  | KW_FALSE                        { EBool false }

  /* A call must come before the bare-variable rule: `f(...)` vs `f`. */
  | f=IDENT LPAREN args=separated_list(COMMA, expr) RPAREN { ECall (f, args) }
  | x=IDENT                         { EVar x }

  /* Parentheses only group; they produce no node — the inner expr IS the value.
     This is why parens disappear from the AST. */
  | LPAREN e=expr RPAREN            { e }

  /* Binary operators. Grouping/associativity comes entirely from the
     precedence table, so all of these can be written in the same flat shape. */
  | e1=expr PLUS    e2=expr         { EBinop (Add, e1, e2) }
  | e1=expr MINUS   e2=expr         { EBinop (Sub, e1, e2) }
  | e1=expr STAR    e2=expr         { EBinop (Mul, e1, e2) }
  | e1=expr SLASH   e2=expr         { EBinop (Div, e1, e2) }
  | e1=expr PERCENT e2=expr         { EBinop (Mod, e1, e2) }
  | e1=expr LT      e2=expr         { EBinop (Lt, e1, e2) }
  | e1=expr GT      e2=expr         { EBinop (Gt, e1, e2) }
  | e1=expr LTE     e2=expr         { EBinop (Lte, e1, e2) }
  | e1=expr GTE     e2=expr         { EBinop (Gte, e1, e2) }
  | e1=expr EQEQ    e2=expr         { EBinop (Eq, e1, e2) }
  | e1=expr NEQ     e2=expr         { EBinop (Neq, e1, e2) }
  | e1=expr ANDAND  e2=expr         { EBinop (And, e1, e2) }
  | e1=expr OROR    e2=expr         { EBinop (Or, e1, e2) }

  /* Unary prefix ops. `%prec UMINUS` etc. force HIGH precedence so that `-x + y`
     is `(-x) + y`, not `-(x + y)`. The MINUS token is reused; the %prec tag is
     what distinguishes "unary minus" from "binary minus" here. */
  | MINUS e=expr %prec UMINUS       { EUnop (Neg, e) }
  | BANG e=expr %prec UNOT          { EUnop (Not, e) }
  | TILDE e=expr %prec UBITNOT      { EUnop (BitNot, e) }
