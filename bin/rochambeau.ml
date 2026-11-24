exception Diagnostic of Surface.span * string

let check ~globals d =
  match Check.validate ~globals d with
  | Ok status -> status
  | Error (Check.Signature reason) ->
      raise (Diagnostic (d.signature.span,
        Printf.sprintf "error while checking the signature of '%s': %s" d.name.value reason))
  | Error (Check.Body reason) ->
      let span = match d.body with Surface.Term t -> t.span | Hole span -> span in
      raise (Diagnostic (span,
        Printf.sprintf "error while checking the body of '%s': %s" d.name.value reason))

let parse_file ~filename source =
  let input = Lexing.from_string source in
  Lexing.set_filename input filename;
  let file =
    try Parser.file Lexer.token input with
    | Parser.Error ->
        let span = Surface.{
          start_pos = Lexing.lexeme_start_p input;
          end_pos = Lexing.lexeme_end_p input;
        } in
        raise (Diagnostic (span, "Syntax error"))
  in
  let basename = Filename.basename filename in
  let expected = Filename.remove_extension basename in
  let name = file.module_name in
  if not (String.equal name.value expected) then
    raise (Diagnostic (name.span,
      Printf.sprintf "Expected module %s for %s, found %s"
        expected basename name.value));
  file

let check_module ~on_goal (file : Surface.file) =
  let process (globals, definitions, open_goals) (d : Surface.declaration) =
    let name = d.name.value in
    if Option.is_some (Globals.lookup name globals) then
      raise (Diagnostic (d.name.span, "Duplicate definition: " ^ name));

    match check ~globals d with
    | Check.Complete def ->
        let entry = Globals.{ signature = def.signature; body = def.body } in
        (Globals.add name entry globals, def :: definitions, open_goals)
    | Check.Incomplete goal ->
        on_goal d.name goal;
        (globals, definitions, open_goals + 1)
  in
  let _, definitions, open_goals =
    List.fold_left process (Globals.empty, [], 0) file.declarations
  in
  (List.rev definitions, open_goals)

let check_file filename =
  let source = In_channel.with_open_bin filename In_channel.input_all in
  let report span message = Diagnostic.show source span message; 1 in
  try
    let file = parse_file ~filename source in
    let on_goal (name : Surface.name) (goal : Check.goal) =
      Diagnostic.show source goal.span ("Open goal in '" ^ name.value ^ "'");
      Printf.eprintf "%s\n" (Pretty.goal goal)
    in
    let definitions, open_goals = check_module ~on_goal file in
    if open_goals > 0 then begin
      Printf.eprintf "Incomplete: %d open goal%s.\n" open_goals
        (if open_goals = 1 then "" else "s");
      1
    end else begin
      let count = List.length definitions in
      Printf.printf "Checked %d declaration%s.\n" count (if count = 1 then "" else "s");
      0
    end
  with
  | Diagnostic (span, message) | Lexer.Lex_error (span, message)
  | Elab.Case_error (span, message) -> report span message
  | Elab.Unbound_name (name, span) -> report span ("Unbound name: " ^ name)
  | Surface.Mismatched_name (signature, head) ->
      report head.span (Printf.sprintf "Expected definition of '%s', found '%s'"
        signature.value head.value)

let () =
  match Sys.argv with
  | [| _; "check"; filename |] ->
      (try exit (check_file filename) with Sys_error message ->
         Printf.eprintf "%s\n" message; exit 1)
  | _ -> prerr_endline "Usage: rochambeau check filename.ro"; exit 2
