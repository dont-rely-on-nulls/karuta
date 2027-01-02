let compile_relation ~branch ~qualifier ({ name; arity } : Ast.head)
    (signature : Types.relation_signature) =
  let attributes = signature.order in
  let multigroup_and_schema, name_pieces =
    qualifier |> Shared.Compiler.ft_of_original_module |> Fun.flip FT.split_at 2
  in
  let name_without_multigroup_and_schema =
    name_pieces |> Fun.flip FT.snoc name
    |> BatIO.to_string (FT.print ~first:"" ~last:"" ~sep:":" BatIO.nwrite)
  in
  let declaration =
    let args =
      if arity = 0 then []
      else List.map string_of_int @@ BatList.range 0 `To (arity - 1)
    in
    Beam.Builder.single_function_declaration name
      (List.map (fun v -> Beam.Builder.Pattern.Variable v) args)
      [
        Beam.Builder.call_with_module
          (Beam.Builder.atom "sakura")
          (Beam.Builder.atom "ask")
          [
            Beam.Builder.map
              (attributes |> FT.enum
              |> BatEnum.map Beam.Builder.atom
              |> BatList.of_enum)
              (List.map Beam.Builder.var args);
            (* TODO: Multi group namespace needs to be treated at some point *)
            Beam.Builder.list_expr
            @@ List.map Beam.Builder.string
                 [
                   "system";
                   "branch";
                   branch;
                   "multigroup";
                   FT.head_exn multigroup_and_schema;
                   "schema";
                   FT.last_exn multigroup_and_schema;
                   "relation";
                   (* TODO: Revisit this when we implement writing the schema.
                     We may not want this name mangling. *)
                   name_without_multigroup_and_schema;
                 ];
          ];
      ]
  in
  let export = Beam.Builder.Attribute.export [ (name, arity) ] in
  (export, declaration)

module Make (Config : sig
  val branch : string
  val connection : Shared.Compiler.Options.sakura
end) : Module.BACKEND = struct
  let compile_relation = compile_relation ~branch:Config.branch

  let initialize_schema (schema : Types.Schema.t) output =
    Shared.Compiler.PredicateMap.iter
      (fun (head : Ast.head) (relation : Types.relation) ->
        if not (BatSet.is_empty relation.facts) then begin
          Logger.simply_error
            (Printf.sprintf "RNT cannot load local facts for %s/%d" head.name
               head.arity);
          raise Exit
        end)
      schema.relations;
    output

  let run _schemas =
    let { Shared.Compiler.Options.address; port; root_module } =
      Config.connection
    in
    let config =
      Printf.sprintf
        "(map 'db_port %d 'db_address %s 'db_root (list_to_atom %s))" port
        (Beam.Serializer.escape_string address)
        (Beam.Serializer.escape_string root_module)
    in
    Executable.run_lazy ~config
end
