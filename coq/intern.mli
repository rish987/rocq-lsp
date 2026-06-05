(*************************************************************************)
(* rocq2lean fork: term internalization exposed for petanque             *)
(*************************************************************************)

(** Internalization (parse + notation / name / scope resolution) of a term,
    producing a [glob_constr] in which notations are expanded to their heads,
    names are resolved to global references, and scopes are resolved -- with
    source locations preserved on every node. *)

type t = Glob_term.glob_constr

(** [of_string ~token ~st ~as_type text] parses [text] as a term and
    internalizes it in state [st]. [as_type] selects type_scope (the
    interpretation used in type position) vs the default term scope. Must be
    run inside Coq's protection (handled here via [State.in_state]). *)
val of_string :
     token:Limits.Token.t
  -> st:State.t
  -> as_type:bool
  -> string
  -> (t, Loc.t) Protect.E.t
