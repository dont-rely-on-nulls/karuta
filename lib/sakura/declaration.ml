open Types

let compile _ _ _ = failwith "TODO"

(* TODO: collect names of every declaration in every schema so we can do
  the check on program initialization. *)

let compile_persisted ({ name; arity } as head : Ast.head)
    ({ content = { original_arg_list; _ }; loc } :
      Ast.Module.decl Location.with_location)
    ({ env = { qualifier; _ } as env; state; _ } as compiler :
      state Shared.Compiler.t) : state Shared.Compiler.t =
  let find_invalid_argument =
    FT.find_opt @@ fun arg ->
    Ast.Expr.is_underscore arg || (not @@ Ast.Expr.is_variable arg)
  in
  (match find_invalid_argument original_arg_list with
  | None -> ()
  | Some invalid ->
      Logger.error invalid.loc
      @@
      if Ast.Expr.is_underscore invalid then
        "Cannot use an underscore when defining an argument for a Sakura \
         persisted predicate"
      else "Every argument in a Sakura predicate definition must be a variable";
      raise Exit);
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
              (original_arg_list |> FT.enum
              |> BatEnum.map
                   (Fun.compose Beam.Builder.atom Ast.Expr.extract_variable)
              |> BatList.of_enum)
              (List.map Beam.Builder.var args);
            (* TODO: the branch is always master for now *)
            (* TODO: Multi group namespace needs to be treated at some point *)
            Beam.Builder.list_expr
            @@ List.map
                 (Fun.compose Beam.Builder.binary
                 @@ Fun.compose FT.singleton Beam.Builder.string)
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
  {
    compiler with
    output = FT.cons (FT.snoc compiler.output declaration) export;
    env =
      {
        env with
        predicates =
          Shared.Compiler.PredicateMap.add head
            {
              Shared.Compiler.original_module = qualifier;
              loc;
              kind = Predicate;
            }
            env.predicates;
      };
  }
