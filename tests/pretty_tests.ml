let show source =
  let input = Lexing.from_string ("module id\n" ^ source ^ "\nend") in
  match (Parser.file Lexer.token input).declarations with
  | [declaration] ->
      (match Check.validate declaration with
       | Ok (Incomplete goal) -> Pretty.goal goal
       | _ -> failwith "expected an open goal")
  | _ -> failwith "expected a single declaration"

let () =
  let signature = "id : (A : Type) → A → A\n" in
  assert (show (signature ^ "id A x = ?") =
          "A : Type\nx : A\n────────\n? : A");
  assert (show (signature ^ "id A = ?") =
          "A : Type\n────────\n? : A → A");
  assert (show (signature ^ "id x x = ?") =
          "x : Type\nx' : x\n────────\n? : x");
  assert (show (signature ^ "id = ?") =
          "────────\n? : (x : Type) → x → x");
  assert (Pretty.term ["A"] Syntax.(Pi (Pi (Var 0, Var 1), Var 1)) =
          "(A → A) → A")
