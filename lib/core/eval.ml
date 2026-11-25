open Syntax

(** Unfold a global definition once at the root of the term. *)
let delta_step ~globals = function
  | Global name ->
      (match Globals.lookup name globals with
       | Some definition -> Some definition.body
       | None -> None)
  | _ -> None

(** One weak-head step. Supplying globals also permits a head delta-step. *)
let rec step ?(globals = Globals.empty) term =
  let step = step ~globals in
  match term with
  (* Root contractions. The argument and constructor fields are used as written. *)
  | App (Lam body, argument) -> Some (Subst.subst ~body ~argument)
  | Fst (Pair (a, _)) -> Some a
  | Snd (Pair (_, b)) -> Some b
  | J { scrutinee = Refl _; refl_case; _ } -> Some refl_case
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
  | J e ->
      Option.map (fun scrutinee -> J { e with scrutinee }) (step e.scrutinee)
  | Global _ -> delta_step ~globals term
  | Var _ | Universe _ | Empty | Unit | Star | Sum _ | Inl _ | Inr _
  | Sigma _ | Pair _ | Pi _ | Lam _ | Id _ | Refl _ -> None

let rec whnf ?(globals = Globals.empty) term =
  match step ~globals term with
  | None -> term
  | Some next -> whnf ~globals next

(** Compute the full beta-normal form of a well-typed core term. *)
let rec normalize term =
  match whnf term with
  | (Var _ | Global _ | Universe _ | Empty | Unit | Star) as atom -> atom

  | Pi (domain, codomain) ->
      Pi (normalize domain, normalize codomain)
  | Lam body -> Lam (normalize body)
  | App (f, arg) -> App (normalize f, normalize arg)

  | Sigma (domain, codomain) ->
      Sigma (normalize domain, normalize codomain)
  | Pair (a, b) -> Pair (normalize a, normalize b)
  | Fst p -> Fst (normalize p)
  | Snd p -> Snd (normalize p)
  | Sigma_elim { motive; pair_case; scrutinee } ->
      Sigma_elim {
        motive = normalize motive;
        pair_case = normalize pair_case;
        scrutinee = normalize scrutinee;
      }

  | Sum (a, b) -> Sum (normalize a, normalize b)
  | Inl a -> Inl (normalize a)
  | Inr b -> Inr (normalize b)
  | Sum_elim { motive; left_case; right_case; scrutinee } ->
      Sum_elim {
        motive = normalize motive;
        left_case = normalize left_case;
        right_case = normalize right_case;
        scrutinee = normalize scrutinee;
      }

  | Unit_elim { motive; star_case; scrutinee } ->
      Unit_elim {
        motive = normalize motive;
        star_case = normalize star_case;
        scrutinee = normalize scrutinee;
      }
  | Absurd { motive; scrutinee } ->
      Absurd {
        motive = normalize motive;
        scrutinee = normalize scrutinee;
      }

  | Id (ty, lhs, rhs) ->
      Id (normalize ty, normalize lhs, normalize rhs)
  | Refl endpoint ->
      Refl (normalize endpoint)
  | J { motive; refl_case; scrutinee } ->
      J {
        motive = normalize motive;
        refl_case = normalize refl_case;
        scrutinee = normalize scrutinee;
      }
