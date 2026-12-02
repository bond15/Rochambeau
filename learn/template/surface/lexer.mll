{
  open Parser
  exception Lex_error of Surface.span * string

  let fail lexbuf message =
    let span = Surface.{ start_pos = Lexing.lexeme_start_p lexbuf;
                         end_pos = Lexing.lexeme_end_p lexbuf } in
    raise (Lex_error (span, message))
}

let letter = ['a'-'z' 'A'-'Z']
let identifier = letter (letter | ['0'-'9' '_' '\''])*

rule token = parse
  | [' ' '\t']+           { token lexbuf }
  | "--" [^ '\n' '\r']*   { token lexbuf }
  | "\r\n" | '\n' | '\r'   { Lexing.new_line lexbuf; NEWLINE }

  | "module" { MODULE } | "end" { END }
  | "Unit" | '1' { UNIT } | "star" { STAR }
  | "inl" { INL } | "inr" { INR }
  | "fst" { FST } | "snd" { SND }
  | "case" { CASE } | "of" { OF }
  | ("Type" | "Empty" | "Id" | "refl" | "J" | "with" | "record") as word
      { fail lexbuf (word ^ " is outside the simply typed fragment") }
  | identifier as name { IDENT name }
  | "→" | "->" { ARROW } | "λ" | '\\' { LAMBDA }
  | "×" | '*' { TIMES } | '+' { PLUS }
  | '(' { LPAREN } | ')' { RPAREN } | ',' { COMMA }
  | '{' { LBRACE } | '}' { RBRACE } | '|' { BAR }
  | ':' { COLON } | '=' { EQUALS } | '_' { WILDCARD }
  | eof { EOF }
  | _   { fail lexbuf "Unexpected character" }
