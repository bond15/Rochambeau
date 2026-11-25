exception Invalid_signature of Surface.name * Surface.span * string
exception Invalid_body of Surface.name * Surface.span * string
exception Duplicate_definition of Surface.name

type goal = {
  span : Surface.span;
  locals : (Surface.name * Syntax.tm) list;  (* newest first, each type scoped over its tail *)
  expected : Syntax.tm;
}

type checked_definition = {
  name : Surface.name;
  signature : Syntax.tm;
  body : Syntax.tm;
}

type status = Complete of checked_definition | Incomplete of goal

(** Bind the supplied parameters to the domains of the checked signature. *)
let goal_for_hole ~globals (decl : Surface.declaration) span signature =
  let rec walk locals expected = function
    | [] -> { span; locals; expected }
    | (parameter : Surface.name) :: rest ->
        match Eval.whnf ~globals expected with
        | Syntax.Pi (domain, codomain) ->
            walk ((parameter, domain) :: locals) codomain rest
        | _ ->
            let reason = "No function parameter in the signature for " ^ parameter.value in
            raise (Invalid_body (decl.name, span, reason))
  in
  walk [] signature decl.parameters

(** Elaborate the signature and check that it inhabits a universe. *)
let check_signature ~globals decl =
  let signature = Elab.signature ~globals decl in
  (try ignore (Typecheck.infer_sort ~globals Context.empty signature)
   with Typecheck.Type_error reason ->
     raise (Invalid_signature (decl.name, decl.signature.span, reason)));
  signature

let check_body ~globals (decl : Surface.declaration) signature =
  match decl.body with
  | Surface.Hole span -> Incomplete (goal_for_hole ~globals decl span signature)
  | Surface.Term rhs ->
      let body = Elab.body ~globals decl.parameters rhs in
      (try Typecheck.check ~globals Context.empty body signature
       with Typecheck.Type_error reason ->
         raise (Invalid_body (decl.name, rhs.span, reason)));
      Complete { name = decl.name; signature; body }

let validate ?(globals = Globals.empty) decl =
  let signature = check_signature ~globals decl in
  check_body ~globals decl signature

let check_item ~globals item =
  let decl =
    match item with
    | Surface.Definition d -> d
    | Surface.Record r -> Elab.elaborate_record r
  in
  if Option.is_some (Globals.lookup decl.name.value globals) then
    raise (Duplicate_definition decl.name);
  decl.name, validate ~globals decl

(** Only completed definitions enter the scope of subsequent declarations. *)
let check_module ~on_goal (file : Surface.file) =
  let rec walk globals definitions open_goals = function
    | [] -> List.rev definitions, open_goals
    | item :: rest ->
        match check_item ~globals item with
        | name, Incomplete goal ->
            on_goal name goal;
            walk globals definitions (open_goals + 1) rest
        | _, Complete def ->
            let entry = Globals.{ signature = def.signature; body = def.body } in
            let globals = Globals.add def.name.value entry globals in
            walk globals (def :: definitions) open_goals rest
  in
  walk Globals.empty [] 0 file.declarations
