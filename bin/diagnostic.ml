exception Source_error of Surface.span * string

let colored_line channel color message =
  if Out_channel.isatty channel then
    Printf.fprintf channel "\027[%dm%s\027[0m\n" color message
  else
    Printf.fprintf channel "%s\n" message

let check_complete () = colored_line stdout 34 "Check Complete"
let error_line message = colored_line stderr 31 message

(* Lexer positions count bytes. Walk UTF-8 characters to align the underline
   with the source text. Expand tabs in both the displayed line and its marker. *)
let show source (span : Surface.span) message =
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
  error_line (Printf.sprintf "%s:%d:%d: %s" pos.pos_fname pos.pos_lnum (start + 1) message);
  Printf.eprintf "  %s\n  %s%s\n" (Buffer.contents line)
    (String.make start ' ') (String.make width '^')

let show_goal source (name : Surface.name) (goal : Check.goal) =
  show source goal.span ("Open goal in '" ^ name.value ^ "'");
  prerr_endline (Pretty.goal goal)

(** Report the first source error against the text that produced it. *)
let report_errors check source =
  let report span message = show source span message; 1 in
  try check source with
  | Source_error (span, message)
  | Lexer.Lex_error (span, message)
  | Elab.Case_error (span, message) -> report span message
  | Elab.Unbound_name (name, span) -> report span ("Unbound name: " ^ name)
  | Check.Duplicate_definition name -> report name.span ("Duplicate definition: " ^ name.value)
  | Check.Invalid_signature (name, span, reason) ->
      report span (Printf.sprintf "error while checking the signature of '%s': %s" name.value reason)
  | Check.Invalid_body (name, span, reason) ->
      report span (Printf.sprintf "error while checking the body of '%s': %s" name.value reason)
  | Surface.Mismatched_name (signature, head) ->
      report head.span (Printf.sprintf "Expected definition of '%s', found '%s'"
        signature.value head.value)
