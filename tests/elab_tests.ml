open Surface

let located value =
  { value; span = { start_pos = Lexing.dummy_pos; end_pos = Lexing.dummy_pos } }

let var x = located (Var x)
let universe = located (Type 0)
let pi x a b = located (Pi (located x, a, b))
let arrow a b = located (Arrow (a, b))
let app f x = located (App (f, x))

let decl name parameters signature body =
  { name = located name; parameters = List.map located parameters;
    signature; body = Term body; span = body.span }

let rhs d = match d.body with Term t -> t | Hole _ -> failwith "expected a term"
let elaborate d = Elab.signature d, Elab.body d.parameters (rhs d)

let () =
  assert (elaborate Surface_examples.id =
          Syntax.(Pi (Universe 0, Pi (Var 0, Var 1)), Lam (Lam (Var 0))));

  let a = var "A" in
  let twice = decl "twice" ["A"; "f"; "x"]
      (pi "A" universe (arrow (arrow a a) (arrow a a)))
      (app (var "f") (app (var "f") (var "x"))) in
  assert (elaborate twice =
          Syntax.(Pi (Universe 0, Pi (Pi (Var 0, Var 1), Pi (Var 1, Var 2))),
                  Lam (Lam (Lam (App (Var 1, App (Var 1, Var 0)))))));

  let package = decl "package" ["A"; "x"]
      (pi "A" universe (arrow a (located (Sigma (located "X", universe, var "X")))))
      (located (Pair (a, var "x"))) in
  assert (elaborate package =
          Syntax.(Pi (Universe 0, Pi (Var 0, Sigma (Universe 0, Var 0))),
                  Lam (Lam (Pair (Var 1, Var 0)))));

  (* The inner A shadows the outer A only in its codomain. *)
  assert (Elab.term [] (pi "A" universe (pi "A" a a)) =
          Syntax.(Pi (Universe 0, Pi (Var 0, Var 0))));

  let occurrence = rhs Surface_examples.id in
  (match Elab.term [] occurrence with
   | exception Elab.Unbound_name ("x", span) -> assert (span = occurrence.span)
   | _ -> failwith "expected an unbound name at the variable occurrence");
  print_endline "Elaboration tests passed";

  List.iter Check.check_declaration [Surface_examples.id; twice; package];
  (match Check.validate Surface_examples.id with
   | Ok (Check.Complete def) ->
       assert (def.name = Surface_examples.id.name);
       assert ((def.signature, def.body) = elaborate Surface_examples.id)
   | _ -> failwith "expected a checked definition for id");
  let expect_rejection d =
    match Check.check_declaration d with
    | exception Typecheck.Type_error _ -> ()
    | () -> failwith ("expected rejection of " ^ d.name.value)
  in
  expect_rejection { package with body = Term (located (Pair (a, a))) };
  (* The body inhabits Type₁, but the parameter's declared domain is ill-formed. *)
  let bad_domain = app universe universe in
  expect_rejection (decl "bad" ["x"] (arrow bad_domain (located (Type 1))) universe);
  print_endline "Declaration checks passed"
