type span = { start_pos : Lexing.position; end_pos : Lexing.position }
type 'a located = { value : 'a; span : span }
type name = string located

type ty = ty_node located
and ty_node =
  | Unit
  | Sum of ty * ty
  | Product of ty * ty
  | Arrow of ty * ty

type pattern = pattern_node located
and pattern_node =
  | PVar of string
  | PWildcard
  | PStar
  | PInl of pattern
  | PInr of pattern
  | PPair of pattern * pattern

type term = term_node located
and term_node =
  | Var of string
  | Star
  | Lam of name * term
  | App of term * term
  | Pair of term * term
  | Fst of term
  | Snd of term
  | Inl of term
  | Inr of term
  | Case of term * branch list
and branch = { pattern : pattern; body : term }

type equation = { patterns : pattern list; body : term; span : span }
type declaration = { name : name; signature : ty; equations : equation list }
type file = { module_name : name; declarations : declaration list }

exception Declaration_error of span * string
