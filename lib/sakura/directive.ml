open Shared.Compiler

let compile :
    (Types.state, Types.directives) runner ->
    Types.state t ->
    Types.directives Ast.Module.directive Location.with_location ->
    Types.state t =
 fun runner
     ({ env = { modules = _; _ } as _env; state; _ } as compiler :
       Types.state t) { content = directive; loc = directive_loc } ->
  match directive with
  | Module _ -> Shared.Directive.compile directive_loc directive compiler runner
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
      BatMap.foldi Declaration.compile_substantial declarations compiler
