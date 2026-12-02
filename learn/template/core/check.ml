open Syntax

exception Type_error of string

(* The nearest binder is at the head of the context. *)
let lookup ctx i =
  if i < 0 then raise (Type_error "Negative variable index");
  match List.nth_opt ctx i with
  | Some ty -> ty
  | None -> raise (Type_error "Unbound variable")

let rec infer ctx = function
  | Var i -> lookup ctx i
  | Star -> Unit
  | Pair (a, b) -> Product (infer ctx a, infer ctx b)
  | App (f, arg) ->
      (match infer ctx f with
       | Arrow (domain, codomain) ->
           check ctx arg domain;
           codomain
       | _ -> raise (Type_error "Application requires a function"))
  | Lam _ | Inl _ | Inr _ ->
      raise (Type_error "Inferring a lambda or injection needs type information")
  | Unit_elim _ | Sum_elim _ | Product_elim _ ->
      raise (Type_error "Check a case expression against its result type")

and check ctx term expected =
  match term, expected with
  | Lam body, Arrow (a, b) -> check (a :: ctx) body b
  | Inl t, Sum (a, _) -> check ctx t a
  | Inr t, Sum (_, b) -> check ctx t b
  | Pair (x, y), Product (a, b) ->
      check ctx x a;
      check ctx y b
  | Unit_elim { scrutinee; star_case }, _ ->
      check ctx scrutinee Unit;
      check ctx star_case expected
  | Sum_elim { scrutinee; left_case; right_case }, _ ->
      (match infer ctx scrutinee with
       | Sum (a, b) ->
           check (a :: ctx) left_case expected;
           check (b :: ctx) right_case expected
       | _ -> raise (Type_error "Sum elimination requires a sum"))
  | Product_elim { scrutinee; pair_case }, _ ->
      (match infer ctx scrutinee with
       | Product (a, b) -> check (b :: a :: ctx) pair_case expected
       | _ -> raise (Type_error "Product elimination requires a product"))
  | (Lam _ | Inl _ | Inr _ | Pair _), _ ->
      raise (Type_error "Constructor does not match the expected type")
  | (Var _ | Star | App _), _ ->
      if not (Equal.equal (infer ctx term) expected) then
        raise (Type_error "Type mismatch")
