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
