open Syntax
open Typecheck

let run_count = ref 0
let failures = ref 0

let test name run =
  incr run_count;
  try run () with exn ->
    incr failures;
    Printf.eprintf "FAIL %s: %s\n%!" name (Printexc.to_string exn)

let rejects run =
  match run () with
  | exception Type_error _ -> ()
  | _ -> failwith "expected Type_error"

let empty = Context.empty
let u = Universe 0
let package = Sigma (u, Var 0)  (* Sigma (A : U0). A *)
let package_ctx = Context.extend package empty
let sum = Sum (Unit, Empty)
let sum_ctx = Context.extend sum empty
let absurd scrutinee = Absurd { scrutinee; motive = Unit }
let unit_case star_case = Unit_elim { scrutinee = Star; motive = Unit; star_case }

(* In the context A : U0, s : A + A, both branches return their payload
   at type A. Inside the motive, A is two binders away. *)
let payload_ctx = empty |> Context.extend u |> Context.extend (Sum (Var 0, Var 0))
let payload_case right_case =
  Sum_elim { scrutinee = Var 0; motive = Var 2; left_case = Var 0; right_case }

(* For p : Sigma (A : U0). A, the motive is z.fst z.
   In the branch (A, x), the required result is x : A. *)
let unpack pair_case =
  Sigma_elim { scrutinee = Var 0; motive = Fst (Var 0); pair_case }

let () =
  test "variable lookup weakens across newer declarations" (fun () ->
    let ctx = empty |> Context.extend u |> Context.extend (Var 0) |> Context.extend Unit in
    assert (infer ctx (Var 1) = Var 2));
  test "unbound variables are rejected" (fun () ->
    List.iter (fun i -> rejects (fun () -> infer empty (Var i))) [-1; 0]);
  test "shifting respects the Pi binder" (fun () ->
    let ty = Pi (Var 0, App (Var 1, Var 0)) in
    assert (Subst.shift ~by:1 ~cutoff:0 ty = Pi (Var 1, App (Var 2, Var 0))));
  test "substitution avoids capture and removes the binder" (fun () ->
    let body = Lam (Pair (Var 1, Pair (Var 0, Var 2))) in
    assert (Subst.subst ~body ~argument:(Inl (Var 0)) =
            Lam (Pair (Inl (Var 1), Pair (Var 0, Var 1)))));

  test "unit and empty inhabit U0, and star inhabits unit" (fun () ->
    assert (infer empty Unit = u && infer empty Empty = u && infer empty Star = Unit));
  test "universe level and upward cumulativity" (fun () ->
    assert (infer empty u = Universe 1);
    check empty u (Universe 2));
  test "cumulativity does not go downward or equate levels" (fun () ->
    rejects (fun () -> check empty (Universe 1) u);
    assert (not (Equal.equal u (Universe 1))));
  test "unrepresentable universe successors are rejected" (fun () ->
    List.iter (fun i -> rejects (fun () -> infer empty (Universe i))) [-1; max_int]);
  test "type formers take the maximum universe" (fun () ->
    assert (infer_sort empty (Sum (Unit, u)) = 1);
    assert (infer_sort empty (Pi (Unit, u)) = 1);
    assert (infer_sort empty package = 1));
  test "formation requires types on both sides" (fun () ->
    List.iter (fun ty -> rejects (fun () -> infer_sort empty ty))
      [Sum (Star, Unit); Sum (Unit, Star); Pi (Star, Unit); Pi (Unit, Var 0);
       Sigma (Star, Unit); Sigma (Unit, Var 0)]);

  test "polymorphic identity checks under two binders" (fun () ->
    check empty (Lam (Lam (Var 0))) (Pi (u, Pi (Var 0, Var 1))));
  test "lambda body must match its codomain" (fun () ->
    rejects (fun () -> check empty (Lam (Var 0)) (Pi (Unit, Empty))));
  test "application substitutes the argument into the result type" (fun () ->
    let ctx = Context.extend (Pi (u, Var 0)) empty in
    assert (infer ctx (App (Var 0, Unit)) = Unit);
    rejects (fun () -> infer ctx (App (Var 0, Star))));
  test "dependent pair accepts (Unit, star)" (fun () ->
    check empty (Pair (Unit, Star)) package);
  test "dependent pair rejects (Unit, Unit)" (fun () ->
    rejects (fun () -> check empty (Pair (Unit, Unit)) package));
  test "projections recover the dependent component types" (fun () ->
    assert (infer package_ctx (Fst (Var 0)) = u);
    assert (infer package_ctx (Snd (Var 0)) = Fst (Var 0)));
  test "eliminators reject the wrong head type" (fun () ->
    List.iter (fun t -> rejects (fun () -> infer empty t))
      [App (Star, Star); Fst Star; Snd Star; absurd Star]);
  test "injections check against their respective summands" (fun () ->
    check empty (Inl Star) sum;
    check empty (Inr Star) (Sum (Empty, Unit));
    rejects (fun () -> check empty (Inr Star) sum);
    rejects (fun () -> check empty (Inl Star) (Sum (Empty, Unit))));
  test "empty elimination checks the motive" (fun () ->
    let ctx = Context.extend Empty empty in
    assert (infer ctx (absurd (Var 0)) = Unit);
    rejects (fun () -> infer ctx (Absurd { scrutinee = Var 0; motive = Star })));
  test "unit elimination checks the star branch" (fun () ->
    assert (infer empty (unit_case Star) = Unit);
    rejects (fun () -> infer empty (unit_case Unit)));
  test "coproduct branches preserve outer variables in the motive" (fun () ->
    assert (infer payload_ctx (payload_case (Var 0)) = Var 1);
    rejects (fun () -> infer payload_ctx (payload_case Unit)));
  test "coproduct motive can distinguish the two injections" (fun () ->
    let motive = Sum_elim { scrutinee = Var 0; motive = u;
                            left_case = Unit; right_case = Empty } in
    let cases right_case = Sum_elim { scrutinee = Var 0; motive;
                                      left_case = Star; right_case } in
    (* The scrutinee is index zero in sum_ctx, so C[s/z] has the same syntax as C. *)
    assert (infer sum_ctx (cases (Var 0)) = motive);
    rejects (fun () -> infer sum_ctx (cases Star)));
  test "dependent split binds the second component at index zero" (fun () ->
    assert (infer package_ctx (unpack (Var 0)) = Fst (Var 0));
    rejects (fun () -> infer package_ctx (unpack (Var 1))));

  test "delta unfolds one global at the root" (fun () ->
    let globals = Globals.empty
      |> Globals.add "U" { signature = Universe 0; body = Unit }
      |> Globals.add "V" { signature = Universe 0; body = Global "U" } in
    assert (Eval.delta_step ~globals (Global "V") = Some (Global "U"));
    assert (Eval.delta_step ~globals (Global "U") = Some Unit);
    assert (Eval.delta_step ~globals (Global "missing") = None);
    assert (Eval.delta_step ~globals (Lam (Global "U")) = None);
    assert (Eval.delta_step ~globals Unit = None));
  test "conversion follows aliases in both directions" (fun () ->
    let globals = Globals.empty
      |> Globals.add "U" { signature = u; body = Unit }
      |> Globals.add "V" { signature = u; body = Global "U" } in
    assert (Equal.equal ~globals (Global "V") Unit);
    assert (Equal.equal ~globals Unit (Global "V"));
    check ~globals empty Star (Global "V");
    rejects (fun () -> check ~globals empty Unit (Global "V")));
  test "conversion retries the whole application when arguments differ" (fun () ->
    let fn = Pi (Unit, Unit) in
    let globals = Globals.empty
      |> Globals.add "constant" { signature = fn; body = Lam Star }
      |> Globals.add "identity" { signature = fn; body = Lam (Var 0) } in
    let compare_at name = Equal.equal ~globals
      (App (Global name, Var 0)) (App (Global name, Var 1)) in
    assert (compare_at "constant");
    assert (not (compare_at "identity")));
  test "conversion unfolds the scrutinee of a projection" (fun () ->
    let globals = Globals.add "p" { signature = Sigma (u, Var 0);
                                    body = Pair (Unit, Star) } Globals.empty in
    assert (Equal.equal ~globals (Fst (Global "p")) Unit);
    assert (Equal.equal ~globals Star (Snd (Global "p"))));
  test "pair and sum rules expose aliased types" (fun () ->
    let globals = Globals.empty
      |> Globals.add "P" { signature = Universe 1; body = package }
      |> Globals.add "S" { signature = u; body = sum } in
    let p = Global "P" and s = Global "S" in
    check ~globals empty (Pair (Unit, Star)) p;
    let ctx = Context.extend p empty in
    assert (infer ~globals ctx (Fst (Var 0)) = u);
    assert (infer ~globals ctx (Snd (Var 0)) = Fst (Var 0));
    assert (infer ~globals ctx (unpack (Var 0)) = Fst (Var 0));
    check ~globals empty (Inl Star) s;
    rejects (fun () -> check ~globals empty (Inr Star) s);
    let case = Sum_elim { scrutinee = Var 0; motive = Unit;
                          left_case = Star; right_case = Star } in
    assert (infer ~globals (Context.extend s empty) case = Unit));
  test "sort checking and cumulativity expose aliased universes" (fun () ->
    let globals = Globals.empty
      |> Globals.add "Small" { signature = Universe 1; body = u }
      |> Globals.add "Large" { signature = Universe 2; body = Universe 1 } in
    let small = Global "Small" and large = Global "Large" in
    let ctx = Context.extend small empty in
    assert (infer_sort ~globals ctx (Var 0) = 0);
    check ~globals ctx (Var 0) large;
    rejects (fun () -> check ~globals (Context.extend large empty) (Var 0) small));
  test "weak-head beta leaves an argument under a lambda unevaluated" (fun () ->
    let argument = App (Lam (Var 0), Star) in
    assert (Eval.whnf (App (Lam (Lam (Var 1)), argument)) = Lam argument));
  test "full normalization reduces under a lambda" (fun () ->
    let t = Lam (App (Lam (Var 0), Var 0)) in
    assert (Eval.whnf t = t);
    assert (Eval.normalize t = Lam (Var 0)));
  test "full normalization reduces the argument of a neutral application" (fun () ->
    let t = App (Var 0, Fst (Pair (Star, Star))) in
    assert (Eval.normalize t = App (Var 0, Star)));
  test "full normalization enters the motive and branch of a neutral split" (fun () ->
    let split motive pair_case = Sigma_elim { motive; pair_case; scrutinee = Var 0 } in
    let beta t = App (Lam (Var 0), t) in
    let t = split (beta package) (Pair (beta (Var 1), beta (Var 0))) in
    assert (Eval.normalize t = split package (Pair (Var 1, Var 0))));
  test "split substitutes both open components in order" (fun () ->
    let term = Sigma_elim { scrutinee = Pair (Var 1, Var 0); motive = package;
                            pair_case = Pair (Var 1, Var 0) } in
    assert (Eval.step term = Some (Pair (Var 1, Var 0))));
  test "unit, projections, and case contract at the head" (fun () ->
    let pair = Pair (Unit, Star) in
    let cases scrutinee = Sum_elim { scrutinee; motive = Sum (Unit, Unit);
                                     left_case = Inr (Var 0); right_case = Inl (Var 0) } in
    assert (Eval.step (unit_case Star) = Some Star);
    assert (Eval.step (Fst pair) = Some Unit && Eval.step (Snd pair) = Some Star);
    assert (Eval.step (cases (Inl Star)) = Some (Inr Star));
    assert (Eval.step (cases (Inr Star)) = Some (Inl Star)));
  test "definitional equality compares under binders" (fun () ->
    assert (Equal.equal (Pi (Unit, App (Lam Unit, Var 0))) (Pi (Unit, Unit))));
  test "function eta compares a neutral function in either order" (fun () ->
    let f = Var 0 in
    let expanded = Lam (App (Var 1, Var 0)) in
    assert (Equal.equal expanded f);
    assert (Equal.equal f expanded));
  test "function eta preserves free variables under nested binders" (fun () ->
    (* For f : Unit -> Unit -> Unit, compare f with both orders of x and y. *)
    let expanded = Lam (Lam (App (App (Var 2, Var 1), Var 0))) in
    let swapped = Lam (Lam (App (App (Var 2, Var 0), Var 1))) in
    assert (Equal.equal expanded (Var 0));
    assert (not (Equal.equal swapped (Var 0))));
  test "type checking uses function eta in a type family argument" (fun () ->
    (* F : (Unit -> Unit) -> U0, f : Unit -> Unit, x : F f. *)
    let fn = Pi (Unit, Unit) in
    let ctx = empty |> Context.extend (Pi (fn, u)) |> Context.extend fn
                    |> Context.extend (App (Var 1, Var 0)) in
    check ctx (Var 0) (App (Var 2, Lam (App (Var 2, Var 0)))));
  test "pair eta is absent" (fun () ->
    assert (not (Equal.equal (Pair (Fst (Var 0), Snd (Var 0))) (Var 0))));
  test "check accepts a definitionally equal expected type" (fun () ->
    check empty Star (Unit_elim { scrutinee = Star; motive = u; star_case = Unit }));
  test "bare introductions require an expected type" (fun () ->
    List.iter (fun term -> rejects (fun () -> infer empty term))
      [Lam (Var 0); Pair (Unit, Star); Inl Star; Inr Star]);

  Printf.printf "%d/%d kernel tests passed\n" (!run_count - !failures) !run_count;
  if !failures <> 0 then exit 1
