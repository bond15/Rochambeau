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

type module_state = {
  globals : Globals.t;
  definitions_rev : checked_definition list;
  open_goals : int;
}

let require_fresh globals (name : Surface.name) =
  if Option.is_some (Globals.lookup name.value globals) then
    raise (Duplicate_definition name)

let add_definition state (def : checked_definition) =
  let entry = Globals.{ signature = def.signature; body = def.body } in
  { state with
    globals = Globals.add def.name.value entry state.globals;
    definitions_rev = def :: state.definitions_rev }

let check_declaration ~on_goal state (decl : Surface.declaration) =
  require_fresh state.globals decl.name;
  match validate ~globals:state.globals decl with
  | Complete def -> add_definition state def
  | Incomplete goal ->
      on_goal decl.name goal;
      { state with open_goals = state.open_goals + 1 }

(** Infer the field type under the record binder, then close over it. *)
let add_projection domain state (name, body) =
  require_fresh state.globals name;
  let context = Context.extend domain Context.empty in
  let codomain = Typecheck.infer ~globals:state.globals context body in
  add_definition state
    { name; signature = Syntax.Pi (domain, codomain); body = Syntax.Lam body }

let check_item ~on_goal state = function
  | Surface.Definition decl -> check_declaration ~on_goal state decl
  | Surface.Record record ->
      let decl = Elab.elaborate_record record in
      let state = check_declaration ~on_goal state decl in
      let domain = Syntax.Global record.name.value in
      List.fold_left (add_projection domain) state (Elab.record_projections record)

let check_module ~on_goal (file : Surface.file) =
  let initial = { globals = Globals.empty; definitions_rev = []; open_goals = 0 } in
  let state = List.fold_left (check_item ~on_goal) initial file.declarations in
  List.rev state.definitions_rev, state.open_goals
