(*************************************************************************)
(* rocq2lean fork: term internalization exposed for petanque             *)
(*************************************************************************)

type t = Glob_term.glob_constr

(* Runs inside [State.in_state], so the parser grammar and global environment
   match state [st]. [as_type] selects type_scope (IsType) vs the default term
   scope -- this is what disambiguates e.g. [nat * nat] (prod) from [2 * 2]
   (Nat.mul). *)
let intern_in_env ~as_type (text : string) : t =
  let ce = Procq.parse_string Procq.Constr.lconstr text in
  let env = Global.env () in
  let sigma = Evd.from_env env in
  let tc =
    if as_type then Pretyping.IsType else Pretyping.WithoutTypeConstraint
  in
  Constrintern.intern_gen tc env sigma ce

let of_string ~token ~st ~as_type text =
  State.in_state ~token ~st ~f:(intern_in_env ~as_type) text

(* rocq2lean fork: dump the CANONICAL-STRUCTURE resolution table as
   (projection, value-pattern, solution) name triples — Coq's OWN resolved
   canonical instances (e.g. projection [pred_sort], value [pred _], solution
   [predPredType]). This is the elaboration-metadata sidecar the translator uses
   to supply the instance Lean cannot infer, obtained by CALLING Coq's canonical
   DB (no pretyper fork). Runs in state [st]. *)
let canonical_in_env () : (string * string * string) list =
  let pr_gref g = Pp.string_of_ppcmds (Printer.pr_global g) in
  let pr_val v = Pp.string_of_ppcmds (Structures.ValuePattern.print v) in
  List.map
    (fun (e : Structures.CSTable.entry) ->
      let open Structures.CSTable in
      (pr_gref e.projection, pr_val e.value, pr_gref e.solution))
    (Structures.CSTable.entries ())

let canonical ~token ~st =
  State.in_state ~token ~st ~f:(fun () -> canonical_in_env ()) ()

(* Intern *and* pretype (type inference): resolves notations/names/scopes AND
   fills inferred holes (untyped binders, implicit args). Returns:
   - [sort]: the sort of the elaborated TERM-as-type ("Prop"/"Set"/"Type", or
     "" when [as_type] is false / undeterminable) -- answers "is this a
     proposition?";
   - [type_pp]: the pretty-printed TYPE of the elaborated term. For a name
     ([as_type:false]) this is its full inferred signature (binder types
     filled), which is what binder recovery reads. *)
let elaborate_in_env ~as_type (text : string) : string * string * string =
  let ce = Procq.parse_string Procq.Constr.lconstr text in
  let env = Global.env () in
  let sigma0 = Evd.from_env env in
  let tc =
    if as_type then Pretyping.IsType else Pretyping.WithoutTypeConstraint
  in
  let sigma, ec = Constrintern.interp_open_constr ~expected_type:tc env sigma0 ce in
  let sort =
    if as_type then
      try
        let s = Retyping.get_sort_of env sigma ec in
        if EConstr.ESorts.is_prop sigma s then "Prop"
        else if Sorts.is_set (EConstr.ESorts.kind sigma s) then "Set"
        else "Type"
      with _ -> ""
    else ""
  in
  let type_pp =
    try Pp.string_of_ppcmds
          (Printer.pr_econstr_env env sigma (Retyping.get_type_of env sigma ec))
    with _ -> ""
  in
  (* The fully ELABORATED term itself (canonical structures / implicit args /
     coercions all resolved) — `@mem T (predPredType T) A` for `mem A`. Lets the
     rocq2lean translator render Coq's resolved form instead of reimplementing
     canonical-structure inference. *)
  let term_pp =
    try Pp.string_of_ppcmds (Printer.pr_econstr_env env sigma ec)
    with _ -> ""
  in
  (sort, type_pp, term_pp)

let elaborate ~token ~st ~as_type text =
  State.in_state ~token ~st ~f:(elaborate_in_env ~as_type) text
