open Syntax

module Names = Set.Make (String)

(* Reserve global names before choosing display names for local binders. *)
let rec collect_globals names = function
  | Global name -> Names.add name names
  | Var _ | Universe _ | Empty | Unit | Star -> names
  | Refl t | Lam t | Inl t | Inr t | Fst t | Snd t -> collect_globals names t
  | Pi (a, b) | Sigma (a, b) | App (a, b) | Pair (a, b) | Sum (a, b) ->
      collect_globals (collect_globals names a) b
  | Id (ty, lhs, rhs) -> List.fold_left collect_globals names [ty; lhs; rhs]
  | J e -> List.fold_left collect_globals names [e.scrutinee; e.motive; e.refl_case]
  | Absurd e -> List.fold_left collect_globals names [e.scrutinee; e.motive]
  | Unit_elim e -> List.fold_left collect_globals names [e.scrutinee; e.motive; e.star_case]
  | Sum_elim e ->
      List.fold_left collect_globals names [e.scrutinee; e.motive; e.left_case; e.right_case]
  | Sigma_elim e -> List.fold_left collect_globals names [e.scrutinee; e.motive; e.pair_case]

let rec fresh globals names name =
  if Names.mem name globals || List.mem name names then fresh globals names (name ^ "'")
  else name

(** Render a well-scoped core term. The names are in de Bruijn order. *)
let term names t =
  let globals = collect_globals Names.empty t in
  (* Marking a binder when we print a reference to it lets us use A → B
     for a nondependent Pi, including underneath other binders. *)
  let rec print env precedence t =
    let group level s = if level < precedence then "(" ^ s ^ ")" else s in
    let binder () =
      let name = fresh globals (List.map fst env) "x" in
      (name, ref false)
    in
    let call head args =
      group 2 (String.concat " " (head :: List.map (print env 3) args))
    in
    match t with
    | Var i ->
        let name, used = List.nth env i in
        used := true;
        name
    | Global name -> name
    | Universe 0 -> "Type"
    | Universe i -> "Type " ^ string_of_int i
    | Empty -> "Empty"
    | Unit -> "Unit"
    | Star -> "star"
    | Pi (a, b) ->
        let (name, used) as x = binder () in
        let result = print (x :: env) 0 b in
        let domain =
          if !used then "(" ^ name ^ " : " ^ print env 0 a ^ ")"
          else print env 1 a
        in
        group 0 (domain ^ " → " ^ result)
    | Sigma (a, b) ->
        let (name, _) as x = binder () in
        group 0 ("Σ[ " ^ name ^ " ∈ " ^ print env 0 a ^ " ] " ^ print (x :: env) 0 b)
    | Lam body ->
        let (name, _) as x = binder () in
        group 0 ("λ " ^ name ^ " → " ^ print (x :: env) 0 body)
    | App (f, a) -> call (print env 2 f) [a]
    | Pair (a, b) -> "(" ^ print env 0 a ^ " , " ^ print env 0 b ^ ")"
    | Sum (a, b) -> group 1 (print env 2 a ^ " + " ^ print env 2 b)
    | Inl a -> call "inl" [a]
    | Inr b -> call "inr" [b]
    | Fst p -> call "fst" [p]
    | Snd p -> call "snd" [p]
    | Id (ty, lhs, rhs) -> call "Id" [ty; lhs; rhs]
    | Refl endpoint -> call "refl" [endpoint]
    | J e ->
        let names = List.map fst env in
        let y = fresh globals names "y" in
        let q = fresh globals (y :: names) "q" in
        let motive_env = (q, ref false) :: (y, ref false) :: env in
        group 2 (Printf.sprintf "J %s as %s %s return %s of { %s }"
          (print env 0 e.scrutinee) y q (print motive_env 0 e.motive)
          (print env 0 e.refl_case))
    (* Show motive and branch binders explicitly in core eliminators. *)
    | Absurd e -> call "absurd" [e.scrutinee; Lam e.motive]
    | Unit_elim e -> call "unit-elim" [e.scrutinee; Lam e.motive; e.star_case]
    | Sum_elim e -> call "case" [e.scrutinee; Lam e.motive; Lam e.left_case; Lam e.right_case]
    | Sigma_elim e -> call "split" [e.scrutinee; Lam e.motive; Lam (Lam e.pair_case)]
  in
  print (List.map (fun name -> (name, ref false)) names) 0 t

let goal (g : Check.goal) =
  let globals = List.fold_left (fun acc (_, ty) -> collect_globals acc ty)
                  (collect_globals Names.empty g.expected) g.locals in
  let rec lines names = function
    | [] -> ["────────"; "? : " ^ term names g.expected]
    | ((param : Surface.name), ty) :: rest ->
        let name = fresh globals names param.value in
        (name ^ " : " ^ term names ty) :: lines (name :: names) rest
  in
  String.concat "\n" (lines [] (List.rev g.locals))
