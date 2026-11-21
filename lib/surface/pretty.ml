open Syntax

let rec fresh names name =
  if List.mem name names then fresh names (name ^ "'") else name

(** Render a well-scoped core term. The names are in de Bruijn order. *)
let term names t =
  (* Marking a binder when we print a reference to it lets us use A → B
     for a nondependent Pi, including underneath other binders. *)
  let rec print env precedence t =
    let group level s = if level < precedence then "(" ^ s ^ ")" else s in
    let binder () =
      let name = fresh (List.map fst env) "x" in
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
    (* Show motive and branch binders explicitly in core eliminators. *)
    | Absurd e -> call "absurd" [e.scrutinee; Lam e.motive]
    | Unit_elim e -> call "unit-elim" [e.scrutinee; Lam e.motive; e.star_case]
    | Sum_elim e -> call "case" [e.scrutinee; Lam e.motive; Lam e.left_case; Lam e.right_case]
    | Sigma_elim e -> call "split" [e.scrutinee; Lam e.motive; Lam (Lam e.pair_case)]
  in
  print (List.map (fun name -> (name, ref false)) names) 0 t

let goal (g : Check.goal) =
  let rec lines names = function
    | [] -> ["────────"; "? : " ^ term names g.expected]
    | ((param : Surface.name), ty) :: rest ->
        let name = fresh names param.value in
        (name ^ " : " ^ term names ty) :: lines (name :: names) rest
  in
  String.concat "\n" (lines [] (List.rev g.locals))
