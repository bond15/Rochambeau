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
  Printf.eprintf "%s:%d:%d: %s\n  %s\n  %s%s\n"
    pos.pos_fname pos.pos_lnum (start + 1) message (Buffer.contents line)
    (String.make start ' ') (String.make width '^')
