%{
  let located start_pos end_pos value =
    Surface.{ value; span = { start_pos; end_pos } }
%}

%token <string> IDENT
%token <int> NAT
%token TYPE ARROW SIGMA IN
%token EMPTY UNIT STAR
%token COLON EQUALS LPAREN RPAREN LBRACKET RBRACKET COMMA
%token NEWLINE EOF
%token HOLE

%start <Surface.declaration list> file
%start <Surface.term> expression
%type <Surface.declaration list> after_decl
%type <Surface.declaration> declaration
%type <Surface.body> declaration_body
%type <Surface.name> identifier
%type <Surface.term> term application atom
%type <Surface.name list> list(identifier)
%type <unit list> nonempty_list(NEWLINE)

%%

expression:
  | t = term EOF  { t }

file:
  | EOF                              { [] }
  | NEWLINE ds = file                { ds }
  | d = declaration ds = after_decl  { d :: ds }

after_decl:
  | EOF                { [] }
  | NEWLINE ds = file  { ds }

declaration:
  | name = identifier COLON signature = term nonempty_list(NEWLINE)
    head = identifier parameters = list(identifier) EQUALS body = declaration_body
      {
        if name.Surface.value <> head.Surface.value then
          raise (Surface.Mismatched_name (name, head));
        Surface.{ name; signature; parameters; body;
                  span = { start_pos = $startpos; end_pos = $endpos } }
      }

declaration_body:
  | t = term  { Surface.Term t }
  | HOLE      { Surface.Hole { start_pos = $startpos; end_pos = $endpos } }

identifier:
  | x = IDENT  { located $startpos $endpos x }

term:
  | LPAREN x = identifier COLON a = term RPAREN ARROW b = term
      { located $startpos $endpos (Surface.Pi (x, a, b)) }
  | a = application ARROW b = term
      { located $startpos $endpos (Surface.Arrow (a, b)) }
  | SIGMA LBRACKET x = identifier IN a = term RBRACKET b = term
      { located $startpos $endpos (Surface.Sigma (x, a, b)) }
  | t = application
      { t }

application:
  | f = application arg = atom
      { located $startpos $endpos (Surface.App (f, arg)) }
  | t = atom
      { t }

atom:
  | EMPTY
      { located $startpos $endpos Surface.Empty }
  | UNIT
      { located $startpos $endpos Surface.Unit }
  | STAR
      { located $startpos $endpos Surface.Star }
  | x = IDENT
      { located $startpos $endpos (Surface.Var x) }
  | TYPE
      { located $startpos $endpos (Surface.Type 0) }
  | TYPE n = NAT
      { located $startpos $endpos (Surface.Type n) }
  | LPAREN a = term COMMA b = term RPAREN
      { located $startpos $endpos (Surface.Pair (a, b)) }
  | LPAREN t = term RPAREN
      { t }
