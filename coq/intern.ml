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
     filled), which is what binder recovery reads;
   - [type_glob]: the DETYPED [glob_constr] of that same type -- the structured
     twin of [type_pp]. The printed form is lossy in exactly the two ways the
     rocq2lean translator cannot tolerate: the printer emits the nametab's
     SHORTEST name (so [nat] is unresolvable and indistinguishable from a
     library's own [nat]) and it RE-APPLIES notations (so [exists f g, P] comes
     back as an [ex] application with no leading binders). A glob carries
     kernames by construction and has no notation layer, so a consumer reads
     structure directly instead of re-parsing a string. Detyped under
     [Flags.raw_print] so no notation/implicit-argument shortening is applied,
     matching the [detyped_type_globs] sidecar the compile driver emits. *)
let elaborate_in_env ~as_type (text : string) :
    string * string * string * t option =
  let ce = Procq.parse_string Procq.Constr.lconstr text in
  let env = Global.env () in
  let sigma0 = Evd.from_env env in
  let tc =
    if as_type then Pretyping.IsType else Pretyping.WithoutTypeConstraint
  in
  let sigma, ec = Constrintern.interp_open_constr ~expected_type:tc env sigma0 ce in
  (* Drain any coercion sites recorded during this pretyping so they don't leak
     into a later `coercion_sites` query. *)
  ignore (Coercion.take_coercion_sites ());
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
  let ty = try Some (Retyping.get_type_of env sigma ec) with _ -> None in
  let type_pp =
    match ty with
    | Some ty -> (
      try Pp.string_of_ppcmds (Printer.pr_econstr_env env sigma ty) with _ -> "")
    | None -> ""
  in
  let type_glob =
    match ty with
    | Some ty -> (
      try
        Some
          (Flags.with_option Flags.raw_print
             (Detyping.detype Detyping.Now env sigma)
             ty)
      with _ -> None)
    | None -> None
  in
  (* The fully ELABORATED term itself (canonical structures / implicit args /
     coercions all resolved) — `@mem T (predPredType T) A` for `mem A`. Lets the
     rocq2lean translator render Coq's resolved form instead of reimplementing
     canonical-structure inference. *)
  let term_pp =
    try Pp.string_of_ppcmds (Printer.pr_econstr_env env sigma ec)
    with _ -> ""
  in
  (sort, type_pp, term_pp, type_glob)

let elaborate ~token ~st ~as_type text =
  State.in_state ~token ~st ~f:(elaborate_in_env ~as_type) text

(* rocq2lean fork: the coercion-insertion sites for [text], as [(bp, ep, coe)]
   where [(bp, ep)] is the BYTE span (in [text]) of the coerced subterm and [coe]
   the coercion function's name. Pretypes [text] (coercions inserted + recorded by
   the patched [Coercion]) then drains [Coercion.take_coercion_sites]. Sites with
   no source loc are dropped (synthetic). Lets the translator splice the coercion
   explicitly instead of relying on Lean's [Coe] search. *)
let coercion_sites_in_env ~as_type (text : string) : (int * int * string) list =
  let ce = Procq.parse_string Procq.Constr.lconstr text in
  let env = Global.env () in
  let sigma0 = Evd.from_env env in
  let tc =
    if as_type then Pretyping.IsType else Pretyping.WithoutTypeConstraint
  in
  ignore (Coercion.take_coercion_sites ());  (* clear any stale sites *)
  let _sigma, _ec = Constrintern.interp_open_constr ~expected_type:tc env sigma0 ce in
  List.filter_map
    (fun (loc, gref) ->
      match loc with
      | Some l ->
        let b, e = Loc.unloc l in
        Some (b, e, Pp.string_of_ppcmds (Printer.pr_global gref))
      | None -> None)
    (Coercion.take_coercion_sites ())

let coercion_sites ~token ~st ~as_type text =
  State.in_state ~token ~st ~f:(coercion_sites_in_env ~as_type) text

(* rocq2lean fork: Coq's COMPUTED implicit-argument mask for a global [name], as
   a per-position classification code. For a section-discharged constant this
   reflects the implicitness Coq actually DECIDED (Set Implicit Arguments +
   inference), including the discharged section vars generalized leftmost — the
   authoritative source the translator uses instead of re-deriving implicitness
   heuristically. Per position:
     0 = EXPLICIT (not implicit);
     1 = implicit, RIGID path (DepRigid / DepFlexAndRigid) — inferable by
         structural unification, so LEAN can infer it too (emit `{x}`);
     2 = implicit, FLEX-only path (DepFlex) — inferable only along a collapsible
         path (`x` in `(P x)`), i.e. the higher-order / canonical-structure case
         Lean's unification CANNOT replicate → keep EXPLICIT + re-apply;
     3 = implicit, MANUAL (`Arguments`-declared; no inference explanation).
   Uses the FIRST (default) implicits mode; [[]] if the name doesn't resolve or
   has no implicits. Runs in state [st] (so [Nametab]/[Impargs] see the same
   environment). *)
let implicit_code (s : Impargs.implicit_status) : int =
  match s with
  | None -> 0
  | Some info ->
    (match info.Impargs.impl_expl with
     | Impargs.DepRigid _ | Impargs.DepFlexAndRigid _ -> 1
     | Impargs.DepFlex _ -> 2
     | Impargs.Manual -> 3)

let implicit_mask_in_env (name : string) : int list =
  try
    let gref = Nametab.locate (Libnames.qualid_of_string name) in
    match Impargs.implicits_of_global gref with
    | (_, statuses) :: _ -> List.map implicit_code statuses
    | [] -> []
  with _ -> []

let implicit_mask ~token ~st name =
  State.in_state ~token ~st ~f:implicit_mask_in_env name
