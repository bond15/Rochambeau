module Core = Simple_pattern_core.Syntax

let rec ty (t : Surface.ty) : Core.ty =
  match t.value with
  | Surface.Unit -> Core.Unit
  | Surface.Sum (a, b) -> Core.Sum (ty a, ty b)
  | Surface.Product (a, b) -> Core.Product (ty a, ty b)
  | Surface.Arrow (a, b) -> Core.Arrow (ty a, ty b)

exception Elab_error of Surface.span * string

(* Core sum elimination stores the left arm first, regardless of source order. *)
let sum_arms span (branches : Surface.branch list) =
  let invalid () =
    raise (Elab_error (span, "A sum case requires exactly one inl and one inr branch"))
  in
  match branches with
  | [a; b] ->
      (match a.pattern.value, b.pattern.value with
       | Surface.PInl l, Surface.PInr r -> (l, a.body), (r, b.body)
       | Surface.PInr r, Surface.PInl l -> (l, b.body), (r, a.body)
       | _ -> invalid ())
  | _ -> invalid ()

let payload_name (pattern : Surface.pattern) =
  match pattern.value with
  | Surface.PVar name -> Some name
  | Surface.PWildcard -> None
  | _ -> raise (Elab_error (pattern.span, "Expected a name or _ for the sum payload"))

let term (bindings : (string * Core.ty) list) body =
  let rec translate names (t : Surface.term) =
    match t.value with
    | Surface.Var x ->
        (match List.find_index (( = ) (Some x)) names with
         | Some i -> Core.Var i
         | None -> raise (Elab_error (t.span, "Unbound variable: " ^ x)))
    | Surface.Star -> Core.Star
    | Surface.Lam (x, body) -> Core.Lam (translate (Some x.value :: names) body)
    | Surface.App (f, x) -> Core.App (translate names f, translate names x)
    | Surface.Pair (x, y) -> Core.Pair (translate names x, translate names y)
    | Surface.Inl x -> Core.Inl (translate names x)
    | Surface.Inr x -> Core.Inr (translate names x)
    | Surface.Fst p ->
        Core.Product_elim { scrutinee = translate names p; pair_case = Core.Var 1 }
    | Surface.Snd p ->
        Core.Product_elim { scrutinee = translate names p; pair_case = Core.Var 0 }
    | Surface.Case (scrutinee, branches) ->
        let left, right = sum_arms t.span branches in
        let arm (payload, body) = translate (payload_name payload :: names) body in
        let scrutinee = translate names scrutinee in
        let left_case = arm left in
        let right_case = arm right in
        Core.Sum_elim { scrutinee; left_case; right_case }
  in
  translate (List.map (fun (name, _) -> Some name) bindings) body
