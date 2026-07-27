(* ============================================================================
   lexer.mll  —  CHARACTERS -> TOKENS  (read this THIRD)
   ============================================================================

   This is an ocamllex file (note the .mll extension). `dune` runs ocamllex on
   it to GENERATE an OCaml module `Lexer` with a function `token`. You don't
   write the scanner by hand — you write rules, ocamllex builds the machine.

   The job: read the source string and emit one TOKEN at a time. Whitespace and
   comments are recognized and thrown away. See parser.mly for what each token
   name (KW_INT, IDENT, ...) means — the token TYPE is defined there, not here.

   File structure (three sections):
     1. { ... }      a header of plain OCaml
     2. let foo = .. named regular-expression abbreviations
     3. rule ... =   the actual scanning rules: pattern { action }
   ============================================================================ *)

{
(* Plain OCaml header. We `open Parser` because the token constructors
   (KW_INT, IDENT, EQ, ...) are declared by the menhir grammar in parser.mly.
   The lexer's whole purpose is to RETURN those constructors. *)
open Parser
exception Lex_error of string     (* raised on an illegal character / bad comment *)
}

(* ---- named regex abbreviations (just shorthands used below) ---- *)
let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z' '_']          (* note: '_' counts as a letter *)
let ident = alpha (alpha | digit)*         (* starts with letter/_, then letters/digits *)

(* ---- the main scanning rule ----
   ocamllex matching rule to keep in mind: among all patterns that match at the
   current position, the LONGEST match wins; if several match the same length,
   the one listed FIRST wins. That single rule explains the ordering below. *)
rule token = parse
  (* Whitespace: match it, then call `token` again to get the NEXT real token.
     This is how spaces/tabs vanish — matched, then recursed past. *)
  | [' ' '\t' '\r']    { token lexbuf }

  (* Newline: same idea, but first bump the line counter. We never use line
     numbers in the lexer itself — we maintain them so the PARSER can produce
     "error at line N" messages later (see main.ml). *)
  | '\n'               { Lexing.new_line lexbuf; token lexbuf }

  (* Comments. Line comment: `//` then everything up to (not incl.) newline,
     then skip. Block comment: switch into the second rule `block_comment`
     below — a single regex can't handle a multi-line, terminated construct. *)
  | "//" [^ '\n']*     { token lexbuf }
  | "/*"               { block_comment lexbuf }

  (* Keywords. These MUST appear before the `ident` rule lower down: the text
     "int" matches both this rule and `ident` at the same length, and
     first-listed wins, so "int" becomes KW_INT (not IDENT "int"). This is the
     classic keywords-before-identifiers ordering trap. *)
  | "int"              { KW_INT }
  | "bool"             { KW_BOOL }
  | "number"           { KW_NUMBER }
  | "char"             { KW_CHAR }
  | "return"           { KW_RETURN }
  | "if"               { KW_IF }
  | "else"             { KW_ELSE }
  | "while"            { KW_WHILE }
  | "true"             { KW_TRUE }
  | "false"            { KW_FALSE }

  (* Literals. `as n` / `as c` / `as s` binds the matched text so the action
     can attach it to the token as a payload. *)
  | digit+ as n        { INT_LIT (int_of_string n) }       (* 123    *)
  | '\'' (_ as c) '\'' { CHAR_LIT c }                       (* 'A' — exactly one char,
                                                               no escapes like '\n' *)
  | ident as s         { IDENT s }                          (* a name; comes AFTER keywords *)

  (* Multi-character operators before their single-char prefixes, so e.g. "=="
     is one EQEQ token rather than two EQ tokens. (Longest-match would handle
     this even if reordered, but listing them together keeps it readable.) *)
  | "=="               { EQEQ }
  | "!="               { NEQ }
  | "<="               { LTE }
  | ">="               { GTE }
  | "&&"               { ANDAND }
  | "||"               { OROR }

  (* Single-character tokens. *)
  | '+'                { PLUS }
  | '-'                { MINUS }
  | '*'                { STAR }
  | '/'                { SLASH }
  | '%'                { PERCENT }
  | '<'                { LT }
  | '>'                { GT }
  | '!'                { BANG }
  | '~'                { TILDE }
  | '='                { EQ }
  | ';'                { SEMI }
  | ','                { COMMA }
  | '('                { LPAREN }
  | ')'                { RPAREN }
  | '{'                { LBRACE }
  | '}'                { RBRACE }

  (* End of input → the EOF token the grammar expects at the top level. *)
  | eof                { EOF }

  (* Catch-all, listed LAST so it only fires when nothing legal matched:
     any other character is a lex error (e.g. '@', '$'). *)
  | _ as c             { raise (Lex_error (Printf.sprintf "unexpected char %C" c)) }

(* ---- the block-comment sub-scanner ----
   This is a second scanning state. We enter it from `token` on seeing "/*".
   Inside, every character is eaten until we see "*/", at which point we jump
   back to normal `token` scanning. Effectively a tiny two-state machine:
   `token` = normal, `block_comment` = inside a comment. *)
and block_comment = parse
  | "*/"               { token lexbuf }                       (* end → resume normal scanning *)
  | '\n'               { Lexing.new_line lexbuf; block_comment lexbuf } (* keep line count right *)
  | _                  { block_comment lexbuf }               (* eat anything else, stay inside *)
  | eof                { raise (Lex_error "unterminated block comment") } (* "/*" with no "*/" *)
