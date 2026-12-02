open Simple_pattern_surface

let parse_file filename =
  In_channel.with_open_bin filename (fun input ->
    let lexbuf = Lexing.from_channel input in
    Lexing.set_filename lexbuf filename;
    try Parser.file Lexer.token lexbuf with
    | Parser.Error ->
        let span = Surface.{ start_pos = Lexing.lexeme_start_p lexbuf;
                             end_pos = Lexing.lexeme_end_p lexbuf } in
        raise (Surface.Declaration_error (span, "Syntax error")))

let report (span : Surface.span) message =
  let pos = span.start_pos in
  Printf.eprintf "%s:%d:%d: %s\n" pos.pos_fname pos.pos_lnum
    (pos.pos_cnum - pos.pos_bol + 1) message;
  1

let run filename =
  try
    ignore (parse_file filename);
    print_endline "Parse complete";
    0
  with
  | Lexer.Lex_error (span, message) | Surface.Declaration_error (span, message) ->
      report span message
  | Sys_error message -> prerr_endline message; 1

let () =
  match Sys.argv with
  | [| _; filename |] -> exit (run filename)
  | _ -> prerr_endline "Usage: exec FILE.ro"; exit 2
