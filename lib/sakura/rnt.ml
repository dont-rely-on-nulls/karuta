let compile_relation
      ~qualifier
      ({name; arity} : Ast.head)
      (signature : Types.relation_signature) =
  let attributes = List.map fst signature in
  let multigroup_and_schema, name_pieces =
    qualifier
    |> Shared.Compiler.ft_of_original_module
    |> Fun.flip FT.split_at 2
  in
  let name_without_multigroup_and_schema =
    name_pieces
    |> Fun.flip FT.snoc name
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
              (List.map Beam.Builder.atom attributes)
              (List.map Beam.Builder.var args);
            (* TODO: the branch is always master for now *)
            (* TODO: Multi group namespace needs to be treated at some point *)
            Beam.Builder.list_expr
            @@ List.map Beam.Builder.string
                 [
                   "system";
                   "branch";
                   "master";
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
