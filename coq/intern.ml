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

(* Intern *and* pretype (type inference): resolves notations/names/scopes AND
   fills inferred holes (untyped binders, implicit args). Returns the sort of
   the elaborated type ("Prop"/"Set"/"Type", or "" when [as_type] is false /
   undeterminable) and the pretty-printed elaborated term. The sort answers
   "is this statement a proposition?"; the printed form carries the inferred
   binder types. *)
let elaborate_in_env ~as_type (text : string) : string * string =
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
  let pp = Pp.string_of_ppcmds (Printer.pr_econstr_env env sigma ec) in
  (sort, pp)

let elaborate ~token ~st ~as_type text =
  State.in_state ~token ~st ~f:(elaborate_in_env ~as_type) text
