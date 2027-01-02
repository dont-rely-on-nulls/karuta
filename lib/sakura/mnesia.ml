open Types
open Beam.Builder

let module_name path = String.concat Module_name.separator (FT.to_list path)

(* The key includes the attribute order used to encode each stored tuple. *)
let relation_key path name attributes =
  tuple
    [
      atom (module_name path);
      atom name;
      attributes |> FT.enum |> BatEnum.map atom |> BatList.of_enum |> list_expr;
    ]

let compile_relation ~qualifier ({ name; arity } : Ast.head) signature =
  let path = Shared.Compiler.ft_of_original_module qualifier in
  let args = List.init arity string_of_int in
  let goal =
    call_with_module (atom "sakura_store") (atom "goal")
      [ relation_key path name signature.order; tuple (List.map var args) ]
  in
  let declaration =
    single_function_declaration name (List.map pattern_var args) [ goal ]
  in
  (Attribute.export [ (name, arity) ], declaration)

let initialize_schema (schema : Schema.t) output =
  let encode ((head : Ast.head), relation) =
    let attributes = relation.signature.order in
    let row fact =
      let value name = Shared.Term.compile (BatMap.String.find name fact) in
      attributes |> FT.enum |> BatEnum.map value |> BatList.of_enum |> tuple
    in
    if BatSet.is_empty relation.facts then None
    else
      let key = relation_key schema.path head.name attributes in
      Some
        (tuple
           [
             key;
             list_expr
               (relation.facts |> BatSet.enum |> BatEnum.map row
              |> BatList.of_enum);
           ])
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
    (schemas |> FT.enum |> BatEnum.map load |> BatList.of_enum
   |> String.concat " ")
    query consume
