(* 
  We have a simply typed language with 
    A := 1 | A + A | A x A | A -> A 


    A file is of the form 

    module Foo 
    
      f : signature
      f p1 p2 p3 .. = b1
      f ... = b2
      f ..

      g : signature
      ...

    end

    so a list of declarations
    which each have a 
      name, signature, and defining equations

    where an equation consists of 
      a list of patterns and a body

    and a pattern is 
      p := x | _ | star | inl p | inr p | (p, p) | (p)



  #### Step 1 - Check Patterns & Equations ####

  we elaborate the signature, then check each equation as written.
  each pattern takes one argument from the signature.
  in this process, we also collect the bindings introduced by the patterns.
  whatever is left of the signature is the expected type of the body.

  For example,
    f : (A + B) -> C -> D
    f (inl x) y = b1
    f (inr _)   = b2

  in the first equation,
    we check (inl x) against A + B and get a binder x : A
    we check y against C and get a binder y : C
    then we check x : A, y : C |- b1 : D

  in the second equation,
    we check (inr _) against A + B and get no binders
    there are no more patterns, so we check |- b2 : C -> D

  #### Step 2 - Padding ####

  the equations can have pattern lists of different lengths.
  for the pattern matrix, we want one pattern per argument.
  we pad the shorter lists with fresh variables
  and apply the body to those variables in order.

    f (inl x) y    = b1
    f (inr _) arg0 = b2 arg0

*)

(* Naive implementation *)

module Surface = Simple_pattern_surface.Surface
module Elab = Simple_pattern_surface.Elab
module Core = Simple_pattern_core.Syntax
module Check = Simple_pattern_core.Check

type padded_equation = {
  patterns : (Surface.pattern * Core.ty) list;
  body : Surface.term;
  span : Surface.span;
}

type padded_declaration = {
  name : Surface.name;
  signature : Core.ty;
  equations : padded_equation list;
}

let rec argument_types (signature : Core.ty) : Core.ty list =
  match signature with
  | Core.Arrow (domain, codomain) -> domain :: argument_types codomain
  | _ -> []

let pad_equation (domains : Core.ty list) (equation : Surface.equation)
    : padded_equation =
  let rec pad position domains (patterns : Surface.pattern list) (body : Surface.term) =
    match domains, patterns with
    | [], [] -> [], body
    | [], extra :: _ ->
        raise (Surface.Declaration_error (extra.span, "Too many argument patterns"))
    | domain :: rest, pattern :: tail ->
        let patterns, body = pad (position + 1) rest tail body in
        (pattern, domain) :: patterns, body
    | domain :: rest, [] ->
        (* Source identifiers cannot start with '$'. *)
        let name = "$arg" ^ string_of_int position in
        let pattern = Surface.{ value = PVar name; span = equation.span } in
        let arg = Surface.{ value = Var name; span = equation.span } in
        let applied = Surface.{ value = App (body, arg); span = body.span } in
        let patterns, body = pad (position + 1) rest [] applied in
        (pattern, domain) :: patterns, body
  in
  let patterns, body = pad 1 domains equation.patterns equation.body in
  { patterns; body; span = equation.span }

exception Pattern_error of Surface.span * string

(* check a pattern has the right shape, 
   return a list of discovered binders and their types *)
let rec check_pattern
    (bindings : (string * Core.ty) list)
    (expected : Core.ty)
    (pattern : Surface.pattern) : (string * Core.ty) list =
  match pattern.value, expected with
  | Surface.PVar x, _ ->
      if List.mem_assoc x bindings then
        raise (Pattern_error (pattern.span, "Repeated pattern variable: " ^ x));
      (x, expected) :: bindings

  | Surface.PWildcard, _ -> bindings
  | Surface.PStar, Core.Unit -> bindings

  | Surface.PInl p, Core.Sum (a, _) -> check_pattern bindings a p
  | Surface.PInr p, Core.Sum (_, b) -> check_pattern bindings b p

  | Surface.PPair (p, q), Core.Product (a, b) ->
      let bindings = check_pattern bindings a p in
      check_pattern bindings b q

  | Surface.PStar, _ ->
      raise (Pattern_error (pattern.span, "star requires Unit"))
  | (Surface.PInl _ | Surface.PInr _), _ ->
      raise (Pattern_error (pattern.span, "An injection pattern requires a sum"))
  | Surface.PPair _, _ ->
      raise (Pattern_error (pattern.span, "A pair pattern requires a product"))

(* Check the written patterns and return their bindings and the expected body type. *)
let rec check_patterns
    (bindings : (string * Core.ty) list)
    (expected : Core.ty)
    (patterns : Surface.pattern list) : (string * Core.ty) list * Core.ty =
  match patterns, expected with
  | [], _ -> bindings, expected
  | pattern :: rest, Core.Arrow (domain, codomain) ->
      let bindings = check_pattern bindings domain pattern in
      check_patterns bindings codomain rest
  | pattern :: _, _ ->
      raise (Pattern_error (pattern.span, "Too many argument patterns"))

let check_equation (signature : Core.ty) (equation : Surface.equation) : unit =
  let bindings, body_type = check_patterns [] signature equation.patterns in
  let body = Elab.term bindings equation.body in
  Check.check (List.map snd bindings) body body_type

let check_and_pad_declaration (decl : Surface.declaration) : padded_declaration =
  let signature = Elab.ty decl.signature in
  let domains = argument_types signature in
  let check_and_pad equation =
    check_equation signature equation;
    pad_equation domains equation
  in
  let equations = List.map check_and_pad decl.equations in
  { name = decl.name; signature; equations }

(*




    Basic pattern matching has 3 steps

    Surface Equations -> Check Equations -> 
    Coverage check -> Case tree -> emit eliminators


    ##### Checking Equations ##### 

    a surface equation is of the form 
      f p1 p2 .. = b

    an equation is part of a declaration
    so we have a signature to check this equation against

    For example, 
      say f : A -> B -> C -> D

      then we need to check that 
        p1 : A
        p2 : B
        etc..

    note that, depending on how many patterns are in the equation, 
    the type of the body changes 
    
    For example, 
      f p1 p2 = b   
        then p1 : A, p2 : B and b : C -> D
    or
      f p1 = b 
        then p1 : A and b : B -> C -> D

    Patterns can also add binders the body needs

    For Example, 
      f x y z = b 
        then x : A, y : B, z : C |- b : D

      OR 

      g : A + B -> C -> D
      g (inl x) _ = b 
        then x : A, not A + B because we have revealted a binder
        _ : C , but there is nothing to check, and we have no binder 
        therefore
          x : A |- b : D

    So when we check the patterns we also 
    - collect bindings : List (String x Core.Ty)
    - adjust the expected : Core.Ty return type
    
    We then check the body b against the final expected type 
    in the context given by bindings.


    ##### Case Tree ##### 
    We have a checked declaration which concists of 
      the elaborated signature as a Core.ty
      and a list of checked equations

    To begin.. 
module Surface = Simple_pattern_surface.Surface
module Elab = Simple_pattern_surface.Elab
module Core = Simple_pattern_core.Syntax
module Check = Simple_pattern_core.Check

type index = int  (* de Bruijn index: 0 is the nearest binder *)


type checked_equation = {
  patterns : Surface.pattern list;
  bindings : (string * Core.ty) list;
  body : Core.tm;
  span : Surface.span;
}

type case_tree =
  | Leaf of Core.tm
  | Split_unit of {
      scrutinee : index;
      star_case : case_tree;
    }
  | Split_sum of {
      scrutinee : index;
      left_case : case_tree;
      right_case : case_tree;
    }
  | Split_product of {
      scrutinee : index;
      pair_case : case_tree;
    }

let rec check_patterns
    (bindings : (string * Core.ty) list)
    (signature : Core.ty)
    (patterns : Surface.pattern list) : (string * Core.ty) list * Core.ty =
  match patterns with
  | [] -> bindings, signature
  | pattern :: rest ->
      match signature with
      | Core.Arrow (domain, codomain) ->
          let bindings = check_pattern bindings domain pattern in
          check_patterns bindings codomain rest
      | _ ->
          raise (Pattern_error (pattern.span, "Too many argument patterns"))

(* The left-hand side determines the bindings and expected type for the body. *)
let check_equation
    (signature : Core.ty)
    (equation : Surface.equation) : checked_equation =
  let bindings, body_type = check_patterns [] signature equation.patterns in
  let body = Elab.term bindings equation.body in
  let context = List.map snd bindings in
  Check.check context body body_type;
  { patterns = equation.patterns; bindings; body; span = equation.span }

let check_declaration (decl : Surface.declaration) : checked_equation list =
  let signature = Elab.ty decl.signature in
  List.map (check_equation signature) decl.equations

let compile_file (file : Surface.file) : checked_equation list list =
  let decls = file.declarations in 
    List.map check_declaration decls


*)