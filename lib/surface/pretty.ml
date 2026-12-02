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
        group 2 (Printf.sprintf "J %s with %s of { %s }"
          (print env 0 e.scrutinee) (print env 3 (Lam (Lam e.motive)))
          (print env 0 e.refl_case))
    | Absurd e -> print_case env precedence e.scrutinee e.motive ""
    | Unit_elim e ->
        print_case env precedence e.scrutinee e.motive ("star → " ^ print env 0 e.star_case)
    | Sum_elim e ->
        let x = fresh globals (List.map fst env) "x" in
        let branch_env = (x, ref false) :: env in
        let branches = Printf.sprintf "inl %s → %s | inr %s → %s" x
          (print branch_env 0 e.left_case) x (print branch_env 0 e.right_case) in
        print_case env precedence e.scrutinee e.motive branches
    | Sigma_elim e ->
        let names = List.map fst env in
        let x = fresh globals names "x" in
        let y = fresh globals (x :: names) "y" in
        let body = print ((y, ref false) :: (x, ref false) :: env) 0 e.pair_case in
        print_case env precedence e.scrutinee e.motive
          (Printf.sprintf "(%s , %s) → %s" x y body)
  and print_case env precedence scrutinee motive branches =
    let s = Printf.sprintf "case %s with %s of { %s }"
      (print env 0 scrutinee) (print env 3 (Lam motive)) branches in
    if precedence > 2 then "(" ^ s ^ ")" else s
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
