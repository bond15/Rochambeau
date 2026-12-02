exception Unbound_name of string * Surface.span
exception Case_error of Surface.span * string

(** Resolve the nearest local binder, then look for a module definition. *)
let resolve ?(globals = Globals.empty) env name span =
  let rec find index = function
    | [] ->
        (match Globals.lookup name globals with
         | Some _ -> Syntax.Global name
         | None -> raise (Unbound_name (name, span)))
    | Some x :: _ when x = name -> Syntax.Var index
    | _ :: rest -> find (index + 1) rest
  in
  find 0 env

(** Apply a motive to a fresh variable under one core binder. *)
let under_motive_binder = function
  | Syntax.Lam body -> body
  | motive -> Syntax.App (Subst.shift ~by:1 ~cutoff:0 motive, Syntax.Var 0)

let rec term ?(globals = Globals.empty) env (t : Surface.term) : Syntax.tm =
  let term = term ~globals in
  match t.value with
  | Surface.Var x ->
      resolve ~globals env x t.span
  | Surface.Type level ->
      Syntax.Universe level
  | Surface.Empty -> Syntax.Empty
  | Surface.Unit -> Syntax.Unit
  | Surface.Star -> Syntax.Star
  | Surface.Pi (x, domain, codomain) ->
      Syntax.Pi (term env domain, term (Some x.value :: env) codomain)
  | Surface.Arrow (domain, codomain) ->
      (* The anonymous Pi binder still occupies index zero in the codomain. *)
      Syntax.Pi (term env domain, term (None :: env) codomain)
  | Surface.Lam (x, body) ->
      Syntax.Lam (term (Some x.value :: env) body)
  | Surface.Sigma (x, domain, codomain) ->
      Syntax.Sigma (term env domain, term (Some x.value :: env) codomain)
  | Surface.App (f, arg) ->
      Syntax.App (term env f, term env arg)
  | Surface.Pair (a, b) ->
      Syntax.Pair (term env a, term env b)
  | Surface.Fst p ->
      Syntax.Fst (term env p)
  | Surface.Snd p ->
      Syntax.Snd (term env p)
  | Surface.Sum (a, b) ->
      Syntax.Sum (term env a, term env b)
  | Surface.Inl a ->
      Syntax.Inl (term env a)
  | Surface.Inr b ->
      Syntax.Inr (term env b)
  | Surface.Id (ty, lhs, rhs) ->
      Syntax.Id (term env ty, term env lhs, term env rhs)
  | Surface.Refl endpoint ->
      Syntax.Refl (term env endpoint)
  | Surface.J { scrutinee; motive; refl_case } ->
      Syntax.J {
        scrutinee = term env scrutinee;
        motive = term env motive |> under_motive_binder |> under_motive_binder;
        refl_case = term env refl_case;
      }
  | Surface.Case { scrutinee; motive; branches } ->
      let scrutinee = term env scrutinee in
      let motive =
        match motive with
        | Some m -> under_motive_binder (term env m)
        | None ->
            raise (Case_error (t.span, "This case needs a 'with <motive>' clause"))
      in
      case_branches ~globals env t.span scrutinee motive branches

and case_branches ~globals env span scrutinee motive (branches : Surface.branch list) =
  let term = term ~globals in
  let open Surface in
  match List.map (fun b -> b.pattern.value, b.body) branches with
  | [] ->
      Syntax.Absurd { scrutinee; motive }
  | [PStar, body] ->
      let star_case = term env body in
      Syntax.Unit_elim { scrutinee; motive; star_case }
  | [PPair (x, y), body] ->
      (* The second component is the nearest binder in the core branch. *)
      let pair_case = term (Some y.value :: Some x.value :: env) body in
      Syntax.Sigma_elim { scrutinee; motive; pair_case }
  | [PInl x, left; PInr y, right]
  | [PInr y, right; PInl x, left] ->
      let left_case = term (Some x.value :: env) left in
      let right_case = term (Some y.value :: env) right in
      Syntax.Sum_elim { scrutinee; motive; left_case; right_case }
  | _ ->
      raise (Case_error (span, "Invalid combination of case branches"))

let signature ?(globals = Globals.empty) (d : Surface.declaration) =
  term ~globals [] d.signature

let body ?(globals = Globals.empty) parameters (rhs : Surface.term) =
  let rec bind env = function
    | [] -> term ~globals env rhs
    | (x : Surface.name) :: rest ->
        Syntax.Lam (bind (Some x.value :: env) rest)
  in
  bind [] parameters

(** Expand a record into an ordinary declaration for checking. *)
let elaborate_record (r : Surface.record_declaration) : Surface.declaration =
  let open Surface in
  let rec record_type = function
    | [] -> { value = Unit; span = r.span }
    | [field] -> field.field_type
    | field :: rest ->
        let tail = record_type rest in
        { value = Sigma (field.field_name, field.field_type, tail); span = r.span }
  in
  {
    name = r.name;
    signature = r.signature;
    parameters = [];
    body = Term (record_type r.fields);
    span = r.span;
  }

(** Each body is in the context of one argument, the record at index zero. *)
let record_projections (record : Surface.record_declaration) =
  let rec walk value = function
    | [] -> []
    | [field] -> [field.Surface.field_name, value]
    | field :: rest ->
        (field.Surface.field_name, Syntax.Fst value)
        :: walk (Syntax.Snd value) rest
  in
  walk (Syntax.Var 0) record.fields
