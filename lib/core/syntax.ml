(** Raw core syntax for Rochambeau V0.

    Terms and types share this syntax. Binders are represented using de Bruijn
    indices: index zero denotes the nearest enclosing binder. *)

type index = int
type level = int

type tm =
  | Var of index
  | Global of string
  | Universe of level
  | Empty
  | Absurd of {
      motive : tm;
      scrutinee : tm;
    }
  | Unit
  | Star
  | Unit_elim of {
      motive : tm;
      star_case : tm;
      scrutinee : tm;
    }
  | Sum of tm * tm
  | Inl of tm
  | Inr of tm
  | Sum_elim of {
      motive : tm;
      left_case : tm;
      right_case : tm;
      scrutinee : tm;
    }
  | Sigma of tm * tm
  | Pair of tm * tm
  | Fst of tm
  | Snd of tm
  | Sigma_elim of {
      motive : tm;
      pair_case : tm;
      scrutinee : tm;
    }
  | Pi of tm * tm
  | Lam of tm
  | App of tm * tm
  | Id of tm * tm * tm  (* Id (A, a, b) *)
  | Refl of tm          (* Refl a proves Id (A, a, a) when a : A *)
  | J of {
      motive : tm;
      refl_case : tm;
      scrutinee : tm;
    }

(** Binding conventions:

    - The second component of [Pi] and [Sigma] is under one binder.
    - The body of [Lam] is under one binder.
    - The motives of [Absurd], [Unit_elim], [Sum_elim], and [Sigma_elim]
      are under one binder for the scrutinee.
    - The motive of [J] is under two binders: index zero is the equality
      proof q, and index one is the endpoint y. Its [refl_case] and
      [scrutinee] are in the surrounding context.
    - Each branch of [Sum_elim] is under one binder for its payload.
    - The [pair_case] of [Sigma_elim] is under two binders: index zero is the
      second component and index one is the first component. *)
