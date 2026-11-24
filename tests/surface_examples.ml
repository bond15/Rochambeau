open Surface

(* Hand-built AST for:
   module id
   id : (A : Type) → A → A
   id A x = x
   end

   Lexing.position counts bytes, including the three bytes of each arrow. *)
let id : declaration =
  let pos byte =
    let header = String.length "module id\n" in
    let line, bol = if byte < 28 then 2, header else 3, header + 28 in
    { Lexing.pos_fname = "id.ro"; pos_lnum = line; pos_bol = bol; pos_cnum = header + byte }
  in
  let span first last = { start_pos = pos first; end_pos = pos last } in
  let at first last value = { value; span = span first last } in
  let arrow = at 20 27 (Arrow (at 20 21 (Var "A"), at 26 27 (Var "A"))) in
  {
    name = at 0 2 "id";
    signature = at 5 27 (Pi (at 6 7 "A", at 10 14 (Type 0), arrow));
    parameters = [at 31 32 "A"; at 33 34 "x"];
    body = Term (at 37 38 (Var "x"));
    span = span 0 38;
  }
