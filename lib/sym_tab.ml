(* ============================================================================
   sym_tab.ml  —  THE SYMBOL TABLE  (read this SECOND)
   ============================================================================

   A "symbol table" answers one question: "given a name, what does it refer
   to?" In this compiler we need that for two different things:
     - variables:  name -> its type        (a `ty Sym_tab.t`)
     - functions:  name -> its definition   (a `func Sym_tab.t`)

   Rather than write two near-identical tables, this one is POLYMORPHIC in the
   stored value: `'a t`. The same code serves both uses; the caller picks `'a`.

   SCOPING via parent pointers
   ---------------------------
   Programs have nested scopes: a variable declared inside an `if` block is not
   visible outside it; but code inside that block CAN see variables from the
   enclosing function. We model this as a chain:

        function scope   (x : int)
              ▲ parent
        if-block scope   (c : char)        <-- lookup "x" here:
                                               miss locally, follow parent, hit.

   Each table knows its `parent` (or None at the top). `lookup` searches the
   current table, and on a miss walks UP the chain. That gives lexical scoping
   almost for free. Note: lookup never walks *down* or *sideways* — inner names
   are invisible to outer scopes, exactly as scoping should behave.
   ============================================================================ *)

(* A table is: an optional parent, plus a hash map of this scope's OWN names.
   `'a` is whatever we store (a `ty`, or a `func`). *)
type 'a t = {
  parent   : 'a t option;
  bindings : (string, 'a) Hashtbl.t;
}

(* Create a fresh, empty scope. Pass `~parent` to chain it under an enclosing
   scope; omit it for a root scope (the global function env, or a function's
   own scope). 16 is just an initial bucket count — it grows as needed. *)
let create ?parent () = { parent; bindings = Hashtbl.create 16 }

(* Bind `name -> value` in THIS scope only. `Hashtbl.replace` overwrites any
   existing binding of the same name in the same scope (so re-declaring a name
   in one scope silently shadows — the language doesn't forbid it here). *)
let add tab name value =
  Hashtbl.replace tab.bindings name value

(* The scoping rule in code. Try this scope; on a miss, recurse into the
   parent. `Option.bind p (fun ...)` means "if there's a parent, search it;
   if not, the whole thing is None (name truly unbound)". *)
let rec lookup tab name =
  match Hashtbl.find_opt tab.bindings name with
  | Some v -> Some v
  | None   -> Option.bind tab.parent (fun p -> lookup p name)

(* Debug helper only — used by ast_print.ml to dump a scope. Lists just THIS
   scope's own bindings (it does NOT follow the parent chain), sorted by name
   so the printed output is deterministic across runs. *)
let bindings_list tab =
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) tab.bindings []
  |> List.sort (fun (a, _) (b, _) -> compare a b)
