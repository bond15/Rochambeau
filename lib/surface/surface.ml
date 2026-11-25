(** Named syntax for .ro source files. Spans include the start position
    and exclude the end position, as reported by the lexer. *)
type span = { start_pos : Lexing.position; end_pos : Lexing.position }
type 'a located = { value : 'a; span : span }
type name = string located

exception Mismatched_name of name * name

type pattern =
  | PStar
  | PInl of name
  | PInr of name
  | PPair of name * name

type term = term_node located
and term_node =
  | Var of string
  | Type of int                    (* Type is level 0, Type 1 is level 1. *)
  | Empty
  | Unit
  | Star
  | Pi of name * term * term       (* (x : A) → B *)
  | Arrow of term * term           (* A → B *)
  | Lam of name * term             (* λ x → t *)
  | Sigma of name * term * term    (* Σ[ x ∈ A ] B *)
  | App of term * term
  | Pair of term * term
  | Fst of term                    (* fst p *)
  | Snd of term                    (* snd p *)
  | Sum of term * term             (* A + B *)
  | Inl of term                    (* inl a *)
  | Inr of term                    (* inr b *)
  | Id of term * term * term
  | Refl of term
  | J of {
      scrutinee : term;
      endpoint_name : name;
      proof_name : name;
      motive : term;
      refl_case : term;
    }
  | Case of {
      scrutinee : term;
      motive : (name * term) option;  (* as z return P, with z bound in P *)
      branches : branch list;
    }

and branch = {
  pattern : pattern located;
  body : term;
}

type body =
  | Term of term
  | Hole of span

type record_field = {
  field_name : name;
  field_type : term;
}

type record_declaration = {
  name : name;
  signature : term;
  fields : record_field list;
  span : span;
}

(** The signature and definition form one declaration.
    Parameters occur in source order and bind in the body. *)
type declaration = {
  name : name;
  signature : term;
  parameters : name list;
  body : body;
  span : span;
}

type module_item =
  | Definition of declaration
  | Record of record_declaration

type file = {
  module_name : name;
  declarations : module_item list;
}
