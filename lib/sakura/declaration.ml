open Types

let compile _ _ _ = failwith "TODO"

(* TODO: collect names of every declaration in every schema so we can do
  the check on program initialization. *)

let compile_substantial ~compile_relation ({ arity } as head : Ast.head)
    ({ content = { original_arg_list; body }; loc } :
      Ast.Module.decl Location.with_location)
    ({ env = { qualifier; _ } as env; state; _ } as compiler :
      state Shared.Compiler.t) : state Shared.Compiler.t =
  if not (FT.is_empty body) then begin
    Logger.error loc "Substantial declarations cannot have a body";
    raise Exit
  end;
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
         substantial predicate"
      else "Every argument in a Sakura predicate definition must be a variable";
      raise Exit);
  let attributes =
    List.map Ast.Expr.extract_variable (FT.to_list original_arg_list)
  in
  if BatSet.String.cardinal (BatSet.String.of_list attributes) <> arity then (
    Logger.error loc "Duplicate attribute name";
    raise Exit);
  if Shared.Compiler.PredicateMap.mem head state.relations then (
    Logger.error loc "Duplicate substantial declaration";
    raise Exit);
  let signature = List.map (fun name -> (name, Any)) attributes in
  let relations =
    Shared.Compiler.PredicateMap.add head { signature; facts = [] }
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
