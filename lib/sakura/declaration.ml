open Types

let compile head (first, rest)
    ({ state; _ } as compiler : state Shared.Compiler.t) =
  let module Relations = Shared.Compiler.PredicateMap in
  let relation =
    match Relations.find_opt head state.relations with
    | Some relation -> relation
    | None ->
        Logger.error first.Location.loc
          (Printf.sprintf "No persisted declaration for %s/%d" head.name
             head.arity);
        raise Exit
  in
  let attribute (name, (value : Ast.Expr.t)) =
    if not (BatSet.is_empty (Shared.Preprocessor.find_variables value.content))
    then begin
      Logger.error value.loc "Sakura facts cannot contain variables";
      raise Exit
    end;
    (name, value)
  in
  let fact (decl : Ast.Module.decl Location.with_location) =
    BatEnum.combine
      (FT.enum relation.signature.order)
      (FT.enum decl.content.original_arg_list)
    |> BatEnum.map attribute |> BatMap.String.of_enum
  in
  let facts =
    first |> FT.cons rest |> FT.enum |> BatEnum.map fact |> BatSet.of_enum
  in
  let relations = Relations.add head { relation with facts } state.relations in
  { compiler with state = { state with relations } }

(* TODO: collect names of every declaration in every schema so we can do
  the check on program initialization. *)

let compile_persisted ~compile_relation ({ arity } as head : Ast.head)
    ({ content = { original_arg_list; body }; loc } :
      Ast.Module.decl Location.with_location)
    ({ env = { qualifier; _ } as env; state; _ } as compiler :
      state Shared.Compiler.t) : state Shared.Compiler.t =
  if not (FT.is_empty body) then begin
    Logger.error loc "Persisted declarations cannot have a body";
    raise Exit
  end;
  let find_invalid_argument =
    FT.find_opt @@ fun arg ->
    Ast.Expr.is_underscore arg || (not @@ Ast.Expr.is_variable arg)
  in
  begin match find_invalid_argument original_arg_list with
  | None -> ()
  | Some invalid ->
      Logger.error invalid.loc
      @@
      if Ast.Expr.is_underscore invalid then
        "Cannot use an underscore when defining an argument for a Sakura \
         persisted predicate"
      else "Every argument in a Sakura predicate definition must be a variable";
      raise Exit
  end;
  let attributes =
    List.map Ast.Expr.extract_variable (FT.to_list original_arg_list)
  in
  if BatSet.String.cardinal (BatSet.String.of_list attributes) <> arity then begin
    Logger.error loc "Duplicate attribute name";
    raise Exit
  end;
  if Shared.Compiler.PredicateMap.mem head state.relations then begin
    Logger.error loc "Duplicate persisted declaration";
    raise Exit
  end;
  let signature =
    {
      types =
        attributes |> BatList.enum
        |> BatEnum.map (fun name -> (name, Any))
        |> BatMap.String.of_enum;
      order = FT.of_list attributes;
    }
  in
  let relations =
    Shared.Compiler.PredicateMap.add head
      { signature; facts = BatSet.empty }
      state.relations
  in
  let export, declaration = compile_relation ~qualifier head signature in
  {
    compiler with
    state = { state with relations };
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
