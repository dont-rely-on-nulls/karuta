open Shared.Compiler

let compile ~compile_relation :
    (Types.state, Types.directives) runner ->
    Types.state t ->
    Types.directives Ast.Module.directive Location.with_location ->
    Types.state t =
 fun runner ({ state; _ } as compiler)
     { content = directive; loc = directive_loc } ->
  match directive with
  | Module _ ->
      let nested = { state with relations = PredicateMap.empty } in
      let result =
        Shared.Directive.compile directive_loc directive
          { compiler with state = nested }
          runner
      in
      { result with state }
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
      BatMap.foldi (Declaration.compile_substantial ~compile_relation) declarations compiler
