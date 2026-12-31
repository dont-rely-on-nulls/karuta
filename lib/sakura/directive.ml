open Shared.Compiler

let compile ~compile_relation :
    (Types.state, Types.directives) runner ->
    Types.state t ->
    Types.directives Ast.Module.directive Location.with_location ->
    Types.state t =
 fun runner compiler { content = directive; loc = directive_loc } ->
  match directive with
  | Module _ ->
      (* A nested schema may define the same relation as its parent. *)
      let initialize_nested init parent name =
        let nested = runner.initialize_nested init parent name in
        {
          nested with
          state = { nested.state with relations = PredicateMap.empty };
          env = { nested.env with predicates = PredicateMap.empty };
        }
      in
      Shared.Directive.compile directive_loc directive compiler
        { runner with initialize_nested }
  | Signature _ ->
      Logger.error directive_loc
        "TODO: Sakura has special treatment for signatures";
      raise Exit
  | DialectSpecific (Ephemeral _declarations) ->
      Logger.error directive_loc
        "TODO: ephemeral directive is not yet implemented";
      raise Exit
  | DialectSpecific (Constraint _declarations) ->
      Logger.error directive_loc
        "TODO: constraint directive is not yet implemented";
      raise Exit
  | DialectSpecific (Substantial declarations) ->
      BatMap.foldi
        (Declaration.compile_substantial ~compile_relation)
        declarations compiler
