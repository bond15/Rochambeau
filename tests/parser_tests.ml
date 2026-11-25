let parse_file source =
  let input = Lexing.from_string source in
  Lexing.set_filename input "id.ro";
  Parser.file Lexer.token input

let parse body =
  let file = parse_file ("module id\n" ^ body ^ "\nend") in
  List.map (function
    | Surface.Definition d -> d
    | Surface.Record _ -> failwith "expected an ordinary definition") file.declarations

let parse_expression source =
  let input = Lexing.from_string source in
  Lexing.set_filename input "<normalize>";
  Parser.expression Lexer.token input

let () =
  let open Surface in
  (match (parse_expression "id A x").value with
   | App ({ value = App ({ value = Var "id"; _ },
                         { value = Var "A"; _ }); _ },
          { value = Var "x"; _ }) -> ()
   | _ -> failwith "expected left-associated application");
  (match parse_expression "id A x)" with
   | exception Parser.Error -> ()
   | _ -> failwith "accepted trailing input")

let () =
  let graph = parse_file {|module Graphs
record Graph : Type 1
  Obj : Type
  Hom : Obj → Obj → Type
end
end|} in
  (match graph.declarations with
   | [Surface.Record r] ->
       assert (r.name.value = "Graph");
       let names = List.map (fun f -> f.Surface.field_name.value) r.fields in
       assert (names = ["Obj"; "Hom"])
   | _ -> failwith "expected a Graph record");

  let id = "id : (A : Type) → A → A\nid A x = x" in
  let empty = parse_file "-- comment\nmodule moduleName\n\nend -- done" in
  assert (empty.module_name.value = "moduleName" && empty.declarations = []);
  List.iter (fun source ->
    match parse_file source with
    | exception Parser.Error -> ()
    | _ -> failwith ("accepted malformed file: " ^ source))
    [""; id; "module Foo\n"; "module Foo\nend\nmodule Bar\nend"];
  assert (parse id = [Surface_examples.id]);
  assert (parse (id ^ "\n") = [Surface_examples.id]);

  let source = String.concat "\n\n" [
    id;
    "twice : (A : Type) → (A → A) → A → A\ntwice A f x = f (f x)";
    "package : (A : Type) → A → Σ[ X ∈ Type ] X\npackage A x = (A , x)";
    "apply : (A : Type) → (A → A → A) → A → A\napply A f x = f x x";
    "level : Type 12\nlevel = Type 11";
  ] in
  let declarations = parse source in
  assert (List.length declarations = 5);
  List.iter (fun d ->
    match Check.validate d with
    | Check.Complete _ -> ()
    | _ -> failwith ("expected a complete definition for " ^ d.name.value)) declarations;

  (match parse "a : Type 1\nb = Type" with
   | exception Surface.Mismatched_name _ -> ()
   | _ -> failwith "accepted mismatched declaration names");
  (match parse "a : Type →\na = Type" with
   | exception Parser.Error -> ()
   | _ -> failwith "accepted an incomplete arrow");
  print_endline "Parser tests passed"
