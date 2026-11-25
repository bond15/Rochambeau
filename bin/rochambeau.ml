(** Parse the source and check that the module name matches the filename. *)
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
        raise (Diagnostic.Source_error (span, "Syntax error"))
  in
  let basename = Filename.basename filename in
  let expected = Filename.remove_extension basename in
  let name = file.module_name in
  if not (String.equal name.value expected) then
    raise (Diagnostic.Source_error (name.span,
      Printf.sprintf "Expected module %s for %s, found %s"
        expected basename name.value));
  file

let print_summary (definitions, open_goals) =
  if open_goals = 0 then begin
    let count = List.length definitions in
    Printf.printf "Checked %d declaration%s.\n" count (if count = 1 then "" else "s");
    0
  end else begin
    Printf.eprintf "Incomplete: %d open goal%s.\n" open_goals (if open_goals = 1 then "" else "s");
    1
  end

let check_source ~filename source =
  let file = parse_file ~filename source in
  let on_goal = Diagnostic.show_goal source in
  print_summary (Check.check_module ~on_goal file)

let check_file filename =
  let source = In_channel.with_open_bin filename In_channel.input_all in
  Diagnostic.report_errors (check_source ~filename) source

(* Dispatch the command and pass its exit status back to the shell. *)
let () =
  match Sys.argv with
  | [| _; "check"; filename |] ->
      (try exit (check_file filename) with Sys_error message ->
         Printf.eprintf "%s\n" message; exit 1)
  | _ ->
      prerr_endline "Usage: rochambeau check filename.ro";
      exit 2
