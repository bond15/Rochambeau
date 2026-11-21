open Syntax

(** Definitional equality of well-typed terms at a common type in the same context. *)
let rec equal left right =
  match Eval.whnf left, Eval.whnf right with
  | Var i, Var j -> i = j
  | Universe i, Universe j -> i = j
  | Empty, Empty | Unit, Unit | Star, Star -> true

  (* Both codomains are already under the same de Bruijn binder. *)
  | Pi (a, b), Pi (a', b')
  | Sigma (a, b), Sigma (a', b') ->
      equal a a' && equal b b'
  | Lam body, Lam body' -> equal body body'

  | Sum (a, b), Sum (a', b')
  | Pair (a, b), Pair (a', b')
  | App (a, b), App (a', b') ->
      equal a a' && equal b b'
  | Inl t, Inl u | Inr t, Inr u
  | Fst t, Fst u | Snd t, Snd u -> equal t u

  (* Eliminators with neutral scrutinees remain in weak-head normal form. *)
  | Absurd l, Absurd r ->
      equal l.scrutinee r.scrutinee && equal l.motive r.motive
  | Unit_elim l, Unit_elim r ->
      equal l.scrutinee r.scrutinee && equal l.motive r.motive
      && equal l.star_case r.star_case
  | Sum_elim l, Sum_elim r ->
      equal l.scrutinee r.scrutinee && equal l.motive r.motive
      && equal l.left_case r.left_case && equal l.right_case r.right_case
  | Sigma_elim l, Sigma_elim r ->
      equal l.scrutinee r.scrutinee && equal l.motive r.motive
      && equal l.pair_case r.pair_case
  | _ -> false
