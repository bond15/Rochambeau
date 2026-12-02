%{
  open Surface

  let located start_pos end_pos value = { value; span = { start_pos; end_pos } }

  (* A signature starts a declaration. Collect the consecutive equations
     bearing that name and preserve their source order. *)
  let declarations rows =
    let rec collect_equations (name : name) acc = function
      | `Equation ((head : name), equation) :: rest ->
          if head.value <> name.value then
            raise (Declaration_error (head.span, "Expected an equation for " ^ name.value));
          collect_equations name (equation :: acc) rest
      | rest -> List.rev acc, rest
    in
    let rec collect = function
      | [] -> []
      | `Equation ((head : name), _) :: _ ->
          raise (Declaration_error (head.span, "Missing signature for " ^ head.value))
      | `Signature (name, signature) :: rest ->
          let equations, remaining = collect_equations name [] rest in
          if equations = [] then
            raise (Declaration_error (name.span, "Missing equation for " ^ name.value));
          { name; signature; equations } :: collect remaining
    in
    collect rows
%}

%token <string> IDENT
%token UNIT STAR INL INR FST SND CASE OF MODULE END
%token ARROW PLUS TIMES LAMBDA LPAREN RPAREN COMMA COLON EQUALS
%token LBRACE RBRACE BAR WILDCARD NEWLINE EOF

%start <Surface.file> file
%start <Surface.term> expression
%start <Surface.ty> type_expression

%%

file:
  | breaks MODULE name=identifier NEWLINE breaks
    rows=list(terminated(row, nonempty_list(NEWLINE))) END breaks EOF
      { Surface.{ module_name = name; declarations = declarations rows } }

row:
  | name=identifier COLON t=ty
      { `Signature (name, t) }
  | name=identifier ps=list(pattern) EQUALS breaks t=term
      { `Equation (name, Surface.{ patterns = ps; body = t;
                                   span = { start_pos = $startpos; end_pos = $endpos } }) }

expression:
  | breaks t=term breaks EOF { t }

type_expression:
  | breaks t=ty breaks EOF { t }

identifier:
  | x=IDENT { located $startpos $endpos x }

ty:
  | a=sum ARROW b=ty { located $startpos $endpos (Surface.Arrow (a, b)) }
  | a=sum            { a }

sum:
  | a=sum PLUS b=product { located $startpos $endpos (Surface.Sum (a, b)) }
  | a=product            { a }

product:
  | a=product TIMES b=type_atom { located $startpos $endpos (Surface.Product (a, b)) }
  | a=type_atom                 { a }

type_atom:
  | UNIT               { located $startpos $endpos Surface.Unit }
  | LPAREN a=ty RPAREN { a }

pattern:
  | x=IDENT     { located $startpos $endpos (Surface.PVar x) }
  | WILDCARD    { located $startpos $endpos Surface.PWildcard }
  | STAR        { located $startpos $endpos Surface.PStar }
  | INL p=pattern { located $startpos $endpos (Surface.PInl p) }
  | INR p=pattern { located $startpos $endpos (Surface.PInr p) }
  | LPAREN p=pattern COMMA q=pattern RPAREN
      { located $startpos $endpos (Surface.PPair (p, q)) }
  | LPAREN p=pattern RPAREN { p }

term:
  | LAMBDA x=identifier ARROW t=term { located $startpos $endpos (Surface.Lam (x, t)) }
  | t=application                    { t }

application:
  | f=application x=atom { located $startpos $endpos (Surface.App (f, x)) }
  | t=atom               { t }

atom:
  | x=IDENT    { located $startpos $endpos (Surface.Var x) }
  | STAR       { located $startpos $endpos Surface.Star }
  | INL t=atom { located $startpos $endpos (Surface.Inl t) }
  | INR t=atom { located $startpos $endpos (Surface.Inr t) }
  | FST t=atom { located $startpos $endpos (Surface.Fst t) }
  | SND t=atom { located $startpos $endpos (Surface.Snd t) }
  | LPAREN t=term COMMA u=term RPAREN { located $startpos $endpos (Surface.Pair (t, u)) }
  | LPAREN t=term RPAREN              { t }
  | CASE t=term OF LBRACE breaks bs=separated_nonempty_list(branch_bar, branch) RBRACE
      { located $startpos $endpos (Surface.Case (t, bs)) }

branch_bar:
  | BAR breaks { () }

branch:
  | p=pattern ARROW breaks t=term breaks { Surface.{ pattern = p; body = t } }

breaks:
  | /* empty */   { () }
  | NEWLINE breaks { () }
