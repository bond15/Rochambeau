type ty =
  | Unit
  | Sum of ty * ty
  | Product of ty * ty
  | Arrow of ty * ty

(** Variables use de Bruijn indices. Index 0 is the nearest binder. *)
type tm =
  | Var of int
  | Star
  | Unit_elim of { scrutinee : tm; star_case : tm }
  | Inl of tm
  | Inr of tm
  | Sum_elim of { scrutinee : tm; left_case : tm; right_case : tm }
  | Pair of tm * tm
  | Product_elim of { scrutinee : tm; pair_case : tm }
  | Lam of tm
  | App of tm * tm

(* Lam and each sum branch bind one variable. In the body of a pair
   branch for (x, y), Var 0 is y and Var 1 is x. *)
