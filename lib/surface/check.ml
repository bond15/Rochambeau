type error = Signature of string | Body of string

let validate d =
  let signature, body = Elab.declaration d in
  match Typecheck.infer_sort Context.empty signature with
  | exception Typecheck.Type_error reason -> Error (Signature reason)
  | _ ->
      match Typecheck.check Context.empty body signature with
      | () -> Ok ()
      | exception Typecheck.Type_error reason -> Error (Body reason)

let check_declaration d =
  match validate d with
  | Ok () -> ()
  | Error (Signature reason | Body reason) -> raise (Typecheck.Type_error reason)
