open Syntax

(** Apply [on_var] at each variable. The cutoff increases by the number
    of binders crossed on the path to that occurrence. *)
let map_vars on_var ~cutoff term =
  let rec walk cutoff = function
    | Var k -> on_var cutoff k
    | (Global _ | Universe _ | Empty | Unit | Star) as constant -> constant
    | Absurd { motive; scrutinee } ->
        (* In every motive z.C, Var 0 names z. The scrutinee is outside its scope. *)
        Absurd { motive = walk (cutoff + 1) motive; scrutinee = walk cutoff scrutinee }
    | Unit_elim { motive; star_case; scrutinee } ->
        (* The star case has no payload to bind. *)
        Unit_elim {
          motive = walk (cutoff + 1) motive;
          star_case = walk cutoff star_case;
          scrutinee = walk cutoff scrutinee;
        }
    | Sum (a, b) -> Sum (walk cutoff a, walk cutoff b)
    | Inl a -> Inl (walk cutoff a)
    | Inr b -> Inr (walk cutoff b)
    | Sum_elim { motive; left_case; right_case; scrutinee } ->
        (* Each branch binds its own payload, so both start one binder deeper. *)
        Sum_elim {
          motive = walk (cutoff + 1) motive;
          left_case = walk (cutoff + 1) left_case;
          right_case = walk (cutoff + 1) right_case;
          scrutinee = walk cutoff scrutinee;
        }
    | Sigma (domain, codomain) ->
        (* In both Sigma (x : A). B and Pi (x : A). B, x scopes only over B. *)
        Sigma (walk cutoff domain, walk (cutoff + 1) codomain)
    | Pair (a, b) -> Pair (walk cutoff a, walk cutoff b)
    | Fst p -> Fst (walk cutoff p)
    | Snd p -> Snd (walk cutoff p)
    | Sigma_elim { motive; pair_case; scrutinee } ->
        (* Splitting (x, y) binds both components: Var 0 is y and Var 1 is x. *)
        Sigma_elim {
          motive = walk (cutoff + 1) motive;
          pair_case = walk (cutoff + 2) pair_case;
          scrutinee = walk cutoff scrutinee;
        }
    | Pi (domain, codomain) ->
        Pi (walk cutoff domain, walk (cutoff + 1) codomain)
    (* Inside the body, Var 0 refers to this lambda's argument. *)
    | Lam body -> Lam (walk (cutoff + 1) body)
    | App (f, arg) -> App (walk cutoff f, walk cutoff arg)
    | Id (ty, lhs, rhs) ->
        Id (walk cutoff ty, walk cutoff lhs, walk cutoff rhs)
    | Refl endpoint ->
        Refl (walk cutoff endpoint)
    | J { motive; refl_case; scrutinee } ->
        (* The motive binds the endpoint y (Var 1) and the proof q (Var 0). *)
        J {
          motive = walk (cutoff + 2) motive;
          refl_case = walk cutoff refl_case;
          scrutinee = walk cutoff scrutinee;
        }
  in
  walk cutoff term

(** [shift ~by ~cutoff term] adds [by] to indices at or above [cutoff].
    The first [cutoff] indices keep their distance to their binders. *)
let shift ~by ~cutoff term =
  map_vars (fun cutoff k -> Var (if k >= cutoff then k + by else k)) ~cutoff term

(** [subst ~body ~argument] substitutes [argument] for the innermost
    context variable of [body] and removes that binder. *)
let subst ~body ~argument =
  let replace depth k =
    if k < depth then Var k         (* Bound inside the body. *)
    else if k = depth then
      (* The argument crosses [depth] binders to reach this occurrence. *)
      shift ~by:depth ~cutoff:0 argument
    else Var (k - 1)                (* One fewer binder to cross. *)
  in
  map_vars replace ~cutoff:0 body
