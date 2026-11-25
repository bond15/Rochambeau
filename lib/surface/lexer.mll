{
  open Parser

  exception Lex_error of Surface.span * string

  let fail lexbuf message =
    let span : Surface.span = {
      start_pos = Lexing.lexeme_start_p lexbuf;
      end_pos = Lexing.lexeme_end_p lexbuf;
    } in
    raise (Lex_error (span, message))
}

let letter = ['a'-'z' 'A'-'Z']
let digit = ['0'-'9']
let ident = letter (letter | digit | '_' | '\'')*

rule token = parse
  | [' ' '\t']+       { token lexbuf }
  | "--" [^ '\r' '\n']* { token lexbuf }
  | "\r\n" | '\n'     { Lexing.new_line lexbuf; NEWLINE }

  | "Type"            { TYPE }
  | "Empty"           { EMPTY }
  | "Unit"            { UNIT }
  | "star"            { STAR }
  | "fst"             { FST }
  | "snd"             { SND }
  | "inl"             { INL }
  | "inr"             { INR }
  | "Id"              { ID }
  | "refl"            { REFL }
  | "J"               { J }
  | "case"            { CASE }
  | "of"              { OF }
  | "as"              { AS }
  | "return"          { RETURN }
  | "module"          { MODULE }
  | "record"          { RECORD }
  | "end"             { END }
  | digit+ as digits  {
      match int_of_string_opt digits with
      | Some n -> NAT n
      | None -> fail lexbuf "Universe level is too large"
    }
  | ident as name     { IDENT name }

  | "→"               { ARROW }
  | "λ"               { LAMBDA }
  | '+'               { PLUS }
  | "Σ"               { SIGMA }
  | "∈"               { IN }
  | ':'               { COLON }
  | '='               { EQUALS }
  | '?'               { HOLE }
  | '('               { LPAREN }
  | ')'               { RPAREN }
  | '['               { LBRACKET }
  | ']'               { RBRACKET }
  | '{'               { LBRACE }
  | '}'               { RBRACE }
  | '|'               { BAR }
  | ','               { COMMA }

  | eof               { EOF }
  | _                 { fail lexbuf "Unexpected character" }
