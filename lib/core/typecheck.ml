open Syntax

exception Type_error of string

(** Instantiate the motive z.C in a branch context. Cutoff 1 keeps z fixed
    while weakening the outer variables across the branch's new binders. *)
let branch_type ~binders motive constructor =
  let body = Subst.shift ~by:binders ~cutoff:1 motive in
  Subst.subst ~body ~argument:constructor

(** Infer a type in a well-formed context. *)
let rec infer ctx = function
  | Var i ->
      (match Context.lookup ctx i with
       | Some ty -> ty
       | None -> raise (Type_error "Unbound variable"))
  | Universe i ->
      if i < 0 || i = max_int then
        raise (Type_error "Universe level out of range");
      Universe (i + 1)
  | Empty | Unit -> Universe 0
  | Star -> Unit
  | Sum (a, b) ->
      let i = infer_sort ctx a in
      let j = infer_sort ctx b in
      Universe (max i j)
  | Pi (a, b) | Sigma (a, b) ->
      let i = infer_sort ctx a in
      let j = infer_sort (Context.extend a ctx) b in
      Universe (max i j)
  | App (f, arg) ->
      (match Eval.whnf (infer ctx f) with
       | Pi (domain, codomain) ->
           check ctx arg domain;
           Subst.subst ~body:codomain ~argument:arg
       | _ -> raise (Type_error "Application requires a function"))
  | Fst p ->
      (match Eval.whnf (infer ctx p) with
       | Sigma (a, _) -> a
       | _ -> raise (Type_error "fst requires a dependent pair"))
  | Snd p ->
      (match Eval.whnf (infer ctx p) with
       | Sigma (_, b) -> Subst.subst ~body:b ~argument:(Fst p)
       | _ -> raise (Type_error "snd requires a dependent pair"))
  | Absurd { motive; scrutinee } ->
      check ctx scrutinee Empty;
      ignore (infer_sort (Context.extend Empty ctx) motive);
      Subst.subst ~body:motive ~argument:scrutinee
  | Unit_elim { motive; star_case; scrutinee } ->
      check ctx scrutinee Unit;
      ignore (infer_sort (Context.extend Unit ctx) motive);
      check ctx star_case (Subst.subst ~body:motive ~argument:Star);
      Subst.subst ~body:motive ~argument:scrutinee
  | Sum_elim { motive; left_case; right_case; scrutinee } ->
      (match Eval.whnf (infer ctx scrutinee) with
       | Sum (a, b) as sum_ty ->
           ignore (infer_sort (Context.extend sum_ty ctx) motive);
           check (Context.extend a ctx) left_case
             (branch_type ~binders:1 motive (Inl (Var 0)));
           check (Context.extend b ctx) right_case
             (branch_type ~binders:1 motive (Inr (Var 0)));
           Subst.subst ~body:motive ~argument:scrutinee
       | _ -> raise (Type_error "case requires a coproduct"))
  | Sigma_elim { motive; pair_case; scrutinee } ->
      (match Eval.whnf (infer ctx scrutinee) with
       | Sigma (a, b) as pair_ty ->
           ignore (infer_sort (Context.extend pair_ty ctx) motive);
           let ctx_x = Context.extend a ctx in
           let ctx_xy = Context.extend b ctx_x in
           check ctx_xy pair_case
             (branch_type ~binders:2 motive (Pair (Var 1, Var 0)));
           Subst.subst ~body:motive ~argument:scrutinee
       | _ -> raise (Type_error "split requires a dependent pair"))
  | Lam _ | Pair _ | Inl _ | Inr _ ->
      raise (Type_error "This term needs an expected type")

(** Check a term against a well-formed expected type in the given context. *)
and check ctx term expected =
  match term, Eval.whnf expected with
  | Lam body, Pi (domain, codomain) ->
      check (Context.extend domain ctx) body codomain
  | Pair (first, second), Sigma (a, b) ->
      check ctx first a;
      check ctx second (Subst.subst ~body:b ~argument:first)
  | Inl arg, Sum (a, _) -> check ctx arg a
  | Inr arg, Sum (_, b) -> check ctx arg b
  | _, expected ->
      let actual = Eval.whnf (infer ctx term) in
      (match actual, expected with
       | Universe i, Universe j when i <= j -> ()  (* Cumulativity. *)
       | _ when Equal.equal actual expected -> ()
       | _ -> raise (Type_error "Type mismatch"))

(** Check that a term is a type and return its universe level. *)
and infer_sort ctx a =
  match Eval.whnf (infer ctx a) with
  | Universe i -> i
  | _ -> raise (Type_error "Expected a type")
