module By_name = Map.Make (String)

(** A checked module definition, closed over local variables. *)
type definition = {
  signature : Syntax.tm;
  body : Syntax.tm;
}

type t = definition By_name.t

let empty : t = By_name.empty
let lookup name (globals : t) = By_name.find_opt name globals

let add name (definition : definition) globals =
  By_name.add name definition globals
