open Syntax

(** One call-by-name weak-head step (section 7 of the theory). *)
let rec step = function
  (* Root contractions. The argument and constructor fields are used as written. *)
  | App (Lam body, argument) -> Some (Subst.subst ~body ~argument)
  | Fst (Pair (a, _)) -> Some a
  | Snd (Pair (_, b)) -> Some b
  | Unit_elim { scrutinee = Star; star_case; _ } -> Some star_case
  | Sum_elim { scrutinee = Inl argument; left_case; _ } ->
      Some (Subst.subst ~body:left_case ~argument)
  | Sum_elim { scrutinee = Inr argument; right_case; _ } ->
      Some (Subst.subst ~body:right_case ~argument)
  | Sigma_elim { scrutinee = Pair (a, b); pair_case; _ } ->
      (* The branch binds x, then y. Substitute b for y with x still in scope.
         Weakening b protects its free variables when we then substitute for x. *)
      let under_x = Subst.subst ~body:pair_case ~argument:(Subst.shift ~by:1 ~cutoff:0 b) in
      Some (Subst.subst ~body:under_x ~argument:a)

  (* Evaluation contexts. Take one step in the function or the scrutinee. *)
  | App (f, a) -> Option.map (fun f' -> App (f', a)) (step f)
  | Fst p -> Option.map (fun p' -> Fst p') (step p)
  | Snd p -> Option.map (fun p' -> Snd p') (step p)
  | Unit_elim e ->
      Option.map (fun scrutinee -> Unit_elim { e with scrutinee }) (step e.scrutinee)
  | Sum_elim e ->
      Option.map (fun scrutinee -> Sum_elim { e with scrutinee }) (step e.scrutinee)
  | Sigma_elim e ->
      Option.map (fun scrutinee -> Sigma_elim { e with scrutinee }) (step e.scrutinee)
  | Absurd e ->
      Option.map (fun scrutinee -> Absurd { e with scrutinee }) (step e.scrutinee)
  | Var _ | Universe _ | Empty | Unit | Star | Sum _ | Inl _ | Inr _
  | Sigma _ | Pair _ | Pi _ | Lam _ -> None

let rec whnf term =
  match step term with
  | None -> term
  | Some next -> whnf next
