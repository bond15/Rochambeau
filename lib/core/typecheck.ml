open Syntax

exception Type_error of string

(** Instantiate the motive z.C in a branch context. Cutoff 1 keeps z fixed
    while weakening the outer variables across the branch's new binders. *)
let branch_type ~binders motive constructor =
  let body = Subst.shift ~by:binders ~cutoff:1 motive in
  Subst.subst ~body ~argument:constructor

let cumulative ~globals actual expected =
  match Eval.whnf ~globals actual with
  | Universe i ->
      (match Eval.whnf ~globals expected with
       | Universe j -> i <= j
       | _ -> false)
  | _ -> false

(** Infer a type in a well-formed context. *)
let rec infer ?(globals = Globals.empty) ctx = function
  | Var i ->
      (match Context.lookup ctx i with
       | Some ty -> ty
       | None -> raise (Type_error "Unbound variable"))
  | Global name ->
      (match Globals.lookup name globals with
       | Some definition -> definition.signature
       | None -> raise (Type_error ("Unknown global: " ^ name)))
  | Universe i ->
      if i < 0 || i = max_int then
        raise (Type_error "Universe level out of range");
      Universe (i + 1)
  | Empty | Unit -> Universe 0
  | Star -> Unit
  | Sum (a, b) ->
      let i = infer_sort ~globals ctx a in
      let j = infer_sort ~globals ctx b in
      Universe (max i j)
  | Pi (a, b) | Sigma (a, b) ->
      let i = infer_sort ~globals ctx a in
      let j = infer_sort ~globals (Context.extend a ctx) b in
      Universe (max i j)
  | App (f, arg) ->
      (match Eval.whnf ~globals (infer ~globals ctx f) with
       | Pi (domain, codomain) ->
           check ~globals ctx arg domain;
           Subst.subst ~body:codomain ~argument:arg
       | _ -> raise (Type_error "Application requires a function"))
  | Fst p ->
      (match Eval.whnf ~globals (infer ~globals ctx p) with
       | Sigma (a, _) -> a
       | _ -> raise (Type_error "fst requires a dependent pair"))
  | Snd p ->
      (match Eval.whnf ~globals (infer ~globals ctx p) with
       | Sigma (_, b) -> Subst.subst ~body:b ~argument:(Fst p)
       | _ -> raise (Type_error "snd requires a dependent pair"))
  | Absurd { motive; scrutinee } ->
      check ~globals ctx scrutinee Empty;
      ignore (infer_sort ~globals (Context.extend Empty ctx) motive);
      Subst.subst ~body:motive ~argument:scrutinee
  | Unit_elim { motive; star_case; scrutinee } ->
      check ~globals ctx scrutinee Unit;
      ignore (infer_sort ~globals (Context.extend Unit ctx) motive);
      check ~globals ctx star_case (Subst.subst ~body:motive ~argument:Star);
      Subst.subst ~body:motive ~argument:scrutinee
  | Sum_elim { motive; left_case; right_case; scrutinee } ->
      (match Eval.whnf ~globals (infer ~globals ctx scrutinee) with
       | Sum (a, b) as sum_ty ->
           ignore (infer_sort ~globals (Context.extend sum_ty ctx) motive);
           check ~globals (Context.extend a ctx) left_case
             (branch_type ~binders:1 motive (Inl (Var 0)));
           check ~globals (Context.extend b ctx) right_case
             (branch_type ~binders:1 motive (Inr (Var 0)));
           Subst.subst ~body:motive ~argument:scrutinee
       | _ -> raise (Type_error "case requires a coproduct"))
  | Sigma_elim { motive; pair_case; scrutinee } ->
      (match Eval.whnf ~globals (infer ~globals ctx scrutinee) with
       | Sigma (a, b) as pair_ty ->
           ignore (infer_sort ~globals (Context.extend pair_ty ctx) motive);
           let ctx_x = Context.extend a ctx in
           let ctx_xy = Context.extend b ctx_x in
           check ~globals ctx_xy pair_case
             (branch_type ~binders:2 motive (Pair (Var 1, Var 0)));
           Subst.subst ~body:motive ~argument:scrutinee
       | _ -> raise (Type_error "split requires a dependent pair"))
  | Lam _ | Pair _ | Inl _ | Inr _ ->
      raise (Type_error "This term needs an expected type")

(** Check a term against a well-formed expected type in the given context. *)
and check ?(globals = Globals.empty) ctx term expected =
  match term with
  | Lam _ | Pair _ | Inl _ | Inr _ ->
      (match term, Eval.whnf ~globals expected with
       | Lam body, Pi (domain, codomain) ->
           check ~globals (Context.extend domain ctx) body codomain
       | Pair (first, second), Sigma (a, b) ->
           check ~globals ctx first a;
           check ~globals ctx second (Subst.subst ~body:b ~argument:first)
       | Inl arg, Sum (a, _) -> check ~globals ctx arg a
       | Inr arg, Sum (_, b) -> check ~globals ctx arg b
       | _ -> raise (Type_error "This term needs an expected type"))
  | _ ->
      let actual = infer ~globals ctx term in
      if not (Equal.equal ~globals actual expected || cumulative ~globals actual expected)
      then raise (Type_error "Type mismatch")

(** Check that a term is a type and return its universe level. *)
and infer_sort ?(globals = Globals.empty) ctx a =
  match Eval.whnf ~globals (infer ~globals ctx a) with
  | Universe i -> i
  | _ -> raise (Type_error "Expected a type")
