exception Diagnostic of Surface.span * string

let check d =
  match Check.validate d with
  | Ok status -> status
  | Error (Check.Signature reason) ->
      raise (Diagnostic (d.signature.span,
        Printf.sprintf "error while checking the signature of '%s': %s" d.name.value reason))
  | Error (Check.Body reason) ->
      let span = match d.body with Surface.Term t -> t.span | Hole span -> span in
      raise (Diagnostic (span,
        Printf.sprintf "error while checking the body of '%s': %s" d.name.value reason))

(* Lexer positions count bytes. Walk UTF-8 characters to align the underline
   with the source text. Expand tabs in both the displayed line and its marker. *)
let show_diagnostic source (span : Surface.span) message =
  let pos = span.start_pos in
  let bol = pos.pos_bol in
  let eol = Option.value (String.index_from_opt source bol '\n') ~default:(String.length source) in
  let eol = if eol > bol && source.[eol - 1] = '\r' then eol - 1 else eol in
  let line = Buffer.create (eol - bol) in
  let offset = ref bol in
  let column = ref 0 in
  let render_until limit =
    while !offset < min limit eol do
      if source.[!offset] = '\t' then begin
        let width = 8 - !column mod 8 in
        Buffer.add_string line (String.make width ' ');
        column := !column + width;
        incr offset
      end else begin
        let bytes = Uchar.utf_decode_length (String.get_utf_8_uchar source !offset) in
        Buffer.add_substring line source !offset bytes;
        offset := !offset + bytes;
        incr column
      end
    done;
    !column
  in
  let start = render_until pos.pos_cnum in
  let width = max 1 (render_until span.end_pos.pos_cnum - start) in
  ignore (render_until eol);
  Printf.eprintf "%s:%d:%d: %s\n  %s\n  %s%s\n"
    pos.pos_fname pos.pos_lnum (start + 1) message (Buffer.contents line)
    (String.make start ' ') (String.make width '^')

let check_file filename =
  let source = In_channel.with_open_bin filename In_channel.input_all in
  let input = Lexing.from_string source in
  Lexing.set_filename input filename;
  let report span message = show_diagnostic source span message; 1 in
  try
    let { Surface.module_name; declarations } = Parser.file Lexer.token input in
    let basename = Filename.basename filename in
    let expected = Filename.remove_extension basename in
    if not (String.equal module_name.value expected) then
      raise (Diagnostic (module_name.span,
        Printf.sprintf "Expected module %s for %s, found %s"
          expected basename module_name.value));
    let open_goals = List.fold_left (fun count d ->
      match check d with
      | Check.Complete -> count
      | Check.Incomplete goal ->
          show_diagnostic source goal.span ("Open goal in '" ^ d.name.value ^ "'");
          Printf.eprintf "%s\n" (Pretty.goal goal);
          count + 1
    ) 0 declarations in
    if open_goals > 0 then begin
      Printf.eprintf "Incomplete: %d open goal%s.\n" open_goals
        (if open_goals = 1 then "" else "s");
      1
    end else begin
      let count = List.length declarations in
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
  | Parser.Error ->
      report Surface.{ start_pos = Lexing.lexeme_start_p input;
                       end_pos = Lexing.lexeme_end_p input } "Syntax error"

let () =
  match Sys.argv with
  | [| _; "check"; filename |] ->
      (try exit (check_file filename) with Sys_error message ->
         Printf.eprintf "%s\n" message; exit 1)
  | _ -> prerr_endline "Usage: rochambeau check filename.ro"; exit 2
