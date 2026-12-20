open Types
open Shared.Compiler

let compile :
    (Types.state, Types.directives) runner ->
    Types.state t ->
    Types.directives Ast.Module.directive Location.with_location ->
    Types.state t =
 fun runner ({ env } as compiler)
     { content = directive; loc = directive_loc } ->
  match directive with
  | DialectSpecific
      (Beam { name; sources; signature = { content = sig_ref; loc = sig_loc } })
    ->
      (* TODO: do something with sources so we can fix the executable *)
      let signature =
        match sig_ref with
        | Ast.Module.Inlined sig_body ->
            Shared.Directive.check_module_not_defined name compiler;
            Shared.Signature.compile directive_loc sig_body compiler
        | Ast.Module.Named sig_name ->
            Shared.Directive.module_with_named_signature name sig_name compiler
              Fun.id
      in
      if not @@ BatMap.String.is_empty signature.content.modules then (
        Logger.error sig_loc "BEAM signatures must have only predicates.";
        Logger.error signature.loc "Signature defined here.";
        raise Exit);
      let predicates =
        BatSet.fold
          (Fun.flip PredicateMap.add
             {
               original_module = (FT.empty, name.content);
               loc = directive_loc;
               kind = BEAM_Function;
             })
          signature.content.predicates PredicateMap.empty
      in
      let module_ =
        Location.add_loc
          (Module
             {
               qualifier = (ft_of_original_module env.qualifier, name.content);
               modules = BatMap.String.empty;
               query = None;
               predicates;
             })
          directive_loc
      in
      {
        compiler with
        env =
          {
            env with
            modules = BatMap.String.add name.content module_ env.modules;
          };
      }
  | Module _ | Signature _ ->
      Shared.Directive.compile directive_loc directive compiler runner
