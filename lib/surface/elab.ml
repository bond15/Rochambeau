exception Unbound_name of string * Surface.span

(** Count binders from the occurrence to the nearest declaration of [name]. *)
let resolve env name span =
  let rec find index = function
    | [] -> raise (Unbound_name (name, span))
    | Some x :: _ when x = name -> index
    | _ :: rest -> find (index + 1) rest
  in
  find 0 env

let rec term env (t : Surface.term) : Syntax.tm =
  match t.value with
  | Surface.Var x ->
      Syntax.Var (resolve env x t.span)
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
  | Surface.Sigma (x, domain, codomain) ->
      Syntax.Sigma (term env domain, term (Some x.value :: env) codomain)
  | Surface.App (f, arg) ->
      Syntax.App (term env f, term env arg)
  | Surface.Pair (a, b) ->
      Syntax.Pair (term env a, term env b)

let signature (d : Surface.declaration) =
  term [] d.signature

let body parameters (rhs : Surface.term) =
  let rec bind env = function
    | [] -> term env rhs
    | (x : Surface.name) :: rest ->
        Syntax.Lam (bind (Some x.value :: env) rest)
  in
  bind [] parameters
