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

(** [elaborate ~st ~as_type text] interns *and* pretypes [text] in state [st],
    returning [(sort, type_pp, term_pp, type_glob)]: the sort of the elaborated
    term-as-type (["Prop"]/["Set"]/["Type"], or [""] when [as_type] is false or
    undeterminable), the pretty-printed *type* of the elaborated term, the
    pretty-printed elaborated term itself, and the DETYPED [glob_constr] of that
    type. For a name ([as_type:false]) the type is its full inferred signature
    (binder types filled), used for binder recovery.

    [type_glob] is the STRUCTURED form of [type_pp], for consumers that must not
    re-parse a printed Rocq term: the printer emits the nametab's shortest name
    and re-applies notations, whereas the glob carries kernames and has no
    notation layer. Detyped under [Flags.raw_print], matching the shape the
    compile-time [detyped_type_globs] sidecar emits. *)
val elaborate :
     token:Limits.Token.t
  -> st:State.t
  -> as_type:bool
  -> string
  -> (string * string * string * t option, Loc.t) Protect.E.t

(** [coercion_sites ~st ~as_type text] pretypes [text] and returns the
    coercion-insertion sites as [(bp, ep, coe)] triples: the byte span of the
    coerced subterm in [text] and the coercion function's name. *)
val coercion_sites :
     token:Limits.Token.t
  -> st:State.t
  -> as_type:bool
  -> string
  -> ((int * int * string) list, Loc.t) Protect.E.t

(** [canonical ~st] dumps the canonical-structure resolution table in state
    [st] as (projection, value-pattern, solution) name triples -- Coq's own
    resolved canonical instances (the elaboration-metadata sidecar). *)
val canonical :
     token:Limits.Token.t
  -> st:State.t
  -> ((string * string * string) list, Loc.t) Protect.E.t

(** [implicit_mask ~st name] returns Coq's COMPUTED implicit-argument mask for
    the global [name] in state [st] as a per-position classification code
    (0 = explicit, 1 = implicit-rigid, 2 = implicit-flex-only, 3 = manual) --
    the implicitness Coq decided for a section-discharged constant, the
    authoritative source for the translator. [[]] if [name] doesn't resolve or
    has no implicits. *)
val implicit_mask :
     token:Limits.Token.t
  -> st:State.t
  -> string
  -> (int list, Loc.t) Protect.E.t
