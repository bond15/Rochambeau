type error = Signature of string | Body of string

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

(** The signature must already have been checked to inhabit a universe. *)
let goal_for_hole ~globals ~span ~parameters ~signature =
  let rec walk locals expected = function
    | [] ->
        Ok { span; locals; expected }
    | (name : Surface.name) :: rest ->
        match Eval.whnf ~globals expected with
        | Syntax.Pi (domain, codomain) ->
            walk ((name, domain) :: locals) codomain rest
        | _ ->
            Error ("No function parameter in the signature for " ^ name.value)
  in
  walk [] signature parameters

let validate ?(globals = Globals.empty) d =
  let signature = Elab.signature ~globals d in
  match Typecheck.infer_sort ~globals Context.empty signature with
  | exception Typecheck.Type_error reason -> Error (Signature reason)
  | _ ->
      match d.body with
      | Surface.Term rhs ->
          let body = Elab.body ~globals d.parameters rhs in
          (match Typecheck.check ~globals Context.empty body signature with
           | () -> Ok (Complete { name = d.name; signature; body })
           | exception Typecheck.Type_error reason -> Error (Body reason))
      | Surface.Hole span ->
          (match goal_for_hole ~globals ~span ~parameters:d.parameters ~signature with
           | Ok goal -> Ok (Incomplete goal)
           | Error reason -> Error (Body reason))

let check_declaration d =
  match validate d with
  | Ok (Complete _) -> ()
  | Ok (Incomplete _) -> raise (Typecheck.Type_error "Declaration has an open goal")
  | Error (Signature reason | Body reason) -> raise (Typecheck.Type_error reason)
