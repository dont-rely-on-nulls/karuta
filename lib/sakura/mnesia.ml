open Types
open Beam.Builder

let module_name path = String.concat Module_name.separator path

(* The key includes the attribute order used to encode each stored tuple. *)
let relation_key path name attributes =
  tuple
    [ atom (module_name path); atom name; list_expr (List.map atom attributes) ]

let compile_relation ~qualifier ({ name; arity } : Ast.head) signature =
  let path = FT.to_list (Shared.Compiler.ft_of_original_module qualifier) in
  let args = List.init arity string_of_int in
  let goal =
    call_with_module (atom "sakura_store") (atom "goal")
      [
        relation_key path name (List.map fst signature);
        tuple (List.map var args);
      ]
  in
  let declaration =
    single_function_declaration name (List.map pattern_var args) [ goal ]
  in
  (Attribute.export [ (name, arity) ], declaration)

let initialize_schema (schema : Schema.t) output =
  let encode ((head : Ast.head), relation) =
    let attributes = List.map fst relation.signature in
    let row fact =
      let value name = Shared.Term.compile (BatMap.String.find name fact) in
      tuple (List.map value attributes)
    in
    match relation.facts with
    | [] -> None
    | facts ->
        let key = relation_key schema.path head.name attributes in
        Some (tuple [ key; list_expr (List.map row facts) ])
  in
  let facts =
    Shared.Compiler.PredicateMap.bindings schema.relations
    |> List.filter_map encode
  in
  let init = single_function_declaration "" [] [ list_expr facts ] in
  FT.cons (FT.snoc output init) (Attribute.export [ ("", 0) ])

let run schemas ~query ~consume =
  let load (schema : Schema.t) =
    Printf.sprintf "(call (list_to_atom %s) '||)"
      (Beam.Serializer.escape_string (module_name schema.path))
  in
  (* Keep OTP application reports out of the query results. *)
  Printf.sprintf
    "(progn (logger:set_module_level 'application_controller 'warning) \
     (sakura_store:run (list %s) (map) %s %s))"
    (String.concat " " (List.map load schemas))
    query consume
