open Syntax

(* A successful structural comparison settles conversion with both heads folded. *)
let same_shape equal left right =
  match left, right with
  | Var i, Var j -> i = j
  | Global x, Global y when String.equal x y -> true
  | Universe i, Universe j -> i = j
  | Empty, Empty | Unit, Unit | Star, Star -> true

  (* Both codomains are already under the same de Bruijn binder. *)
  | Pi (a, b), Pi (a', b')
  | Sigma (a, b), Sigma (a', b') ->
      equal a a' && equal b b'
  | Lam body, Lam body' -> equal body body'
  (* Function eta: compare the body with f applied to the fresh bound variable.
     Shift f under the binder so Var 0 cannot capture its free variables. *)
  | Lam body, f | f, Lam body ->
      let f_under_binder = Subst.shift ~by:1 ~cutoff:0 f in
      equal body (App (f_under_binder, Var 0))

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
  | Id (ty, lhs, rhs), Id (ty', lhs', rhs') ->
      equal ty ty' && equal lhs lhs' && equal rhs rhs'
  | Refl x, Refl y -> equal x y
  | J l, J r ->
      equal l.scrutinee r.scrutinee
      && equal l.motive r.motive
      && equal l.refl_case r.refl_case
  | _ -> false

(** Definitional equality of well-typed terms at a common type in the same context. *)
let rec equal ?(globals = Globals.empty) left right =
  let left = Eval.whnf left in
  let right = Eval.whnf right in
  let equal = equal ~globals in
  same_shape equal left right ||
  (* Both sides are in folded WHNF. Any further head step must unfold a global. *)
  match Eval.step ~globals left, Eval.step ~globals right with
  | Some left', Some right' -> equal left' right'
  | Some left', None -> equal left' right
  | None, Some right' -> equal left right'
  | None, None -> false
