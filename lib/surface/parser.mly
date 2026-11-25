%{
  let located start_pos end_pos value =
    Surface.{ value; span = { start_pos; end_pos } }
%}

%token <string> IDENT
%token <int> NAT
%token TYPE ARROW SIGMA IN
%token EMPTY UNIT STAR
%token FST SND INL INR LAMBDA PLUS
%token ID REFL J
%token CASE OF AS RETURN LBRACE RBRACE BAR
%token COLON EQUALS LPAREN RPAREN LBRACKET RBRACKET COMMA
%token NEWLINE EOF
%token MODULE RECORD END
%token HOLE

%start <Surface.file> file
%start <Surface.term> expression
%type <Surface.module_item list> module_body
%type <Surface.module_item> module_item
%type <Surface.record_field list> record_fields
%type <Surface.declaration> declaration
%type <Surface.body> declaration_body
%type <Surface.name> identifier
%type <Surface.term> term sum application atom
%type <(Surface.name * Surface.term) option> case_motive
%type <Surface.pattern Surface.located> pattern
%type <Surface.branch> branch
%type <Surface.branch list> case_branches branch_tail
%type <unit> line_breaks
%type <Surface.name list> list(identifier)
%type <unit list> nonempty_list(NEWLINE)

%%

expression:
  | t = term EOF  { t }

file:
  | line_breaks MODULE module_name = identifier declarations = module_body END line_breaks EOF
      { Surface.{ module_name; declarations } }

module_body:
  | /* empty */                                      { [] }
  | NEWLINE ds = module_body                         { ds }
  | NEWLINE d = module_item ds = module_body         { d :: ds }

module_item:
  | d = declaration
      { Surface.Definition d }
  | RECORD name = identifier COLON signature = term NEWLINE fields = record_fields END
      { Surface.Record {
          name; signature; fields;
          span = { start_pos = $startpos; end_pos = $endpos };
        } }

record_fields:
  | /* empty */
      { [] }
  | NEWLINE rest = record_fields
      { rest }
  | field_name = identifier COLON field_type = term NEWLINE rest = record_fields
      { Surface.{ field_name; field_type } :: rest }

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
  | LAMBDA x = identifier ARROW body = term
      { located $startpos $endpos (Surface.Lam (x, body)) }
  | a = sum ARROW b = term
      { located $startpos $endpos (Surface.Arrow (a, b)) }
  | SIGMA LBRACKET x = identifier IN a = term RBRACKET b = term
      { located $startpos $endpos (Surface.Sigma (x, a, b)) }
  | t = sum
      { t }

sum:
  | a = sum PLUS b = application
      { located $startpos $endpos (Surface.Sum (a, b)) }
  | t = application
      { t }

application:
  | f = application arg = atom
      { located $startpos $endpos (Surface.App (f, arg)) }
  | t = atom
      { t }

atom:
  | ID ty = atom lhs = atom rhs = atom
      { located $startpos $endpos (Surface.Id (ty, lhs, rhs)) }
  | REFL endpoint = atom
      { located $startpos $endpos (Surface.Refl endpoint) }
  | J p = term AS y = identifier q = identifier RETURN motive = term
    OF LBRACE line_breaks d = term line_breaks RBRACE
      { located $startpos $endpos (Surface.J {
          scrutinee = p; endpoint_name = y; proof_name = q;
          motive; refl_case = d
        }) }
  | CASE scrutinee = term motive = case_motive OF LBRACE line_breaks
    branches = case_branches RBRACE
      { located $startpos $endpos (Surface.Case { scrutinee; motive; branches }) }
  | FST p = atom
      { located $startpos $endpos (Surface.Fst p) }
  | SND p = atom
      { located $startpos $endpos (Surface.Snd p) }
  | INL a = atom
      { located $startpos $endpos (Surface.Inl a) }
  | INR b = atom
      { located $startpos $endpos (Surface.Inr b) }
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

case_motive:
  | /* empty */                               { None }
  | AS x = identifier RETURN result = term    { Some (x, result) }

pattern:
  | STAR
      { located $startpos $endpos Surface.PStar }
  | INL x = identifier
      { located $startpos $endpos (Surface.PInl x) }
  | INR x = identifier
      { located $startpos $endpos (Surface.PInr x) }
  | LPAREN x = identifier COMMA y = identifier RPAREN
      { located $startpos $endpos (Surface.PPair (x, y)) }

branch:
  | pattern = pattern ARROW line_breaks body = term line_breaks
      { Surface.{ pattern; body } }

case_branches:
  | /* empty */                 { [] }
  | b = branch bs = branch_tail { b :: bs }

branch_tail:
  | /* empty */                                 { [] }
  | BAR line_breaks b = branch bs = branch_tail { b :: bs }

line_breaks:
  | /* empty */           { () }
  | NEWLINE line_breaks   { () }
