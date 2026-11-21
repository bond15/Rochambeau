(** A context lists variable types, newest first. Each type is scoped over
    the tail following it, the context in which the variable was declared. *)
type t = Syntax.tm list

let empty : t = []

let extend (ty : Syntax.tm) (ctx : t) : t = ty :: ctx

(** [lookup ctx i] returns the variable's type in [ctx], or [None] if unbound.
    Its stored type crosses its own declaration and the [i] newer ones. *)
let lookup (ctx : t) i =
  if i < 0 then None
  else
    Option.map (Subst.shift ~by:(i + 1) ~cutoff:0) (List.nth_opt ctx i)
