include Types
open Shared.Compiler

(* The shared compiler calls this once per module after all declarations. *)
let compile ~initialize_schema query ({ state; env; _ } as compiler : state t) =
  match query with
  | None when PredicateMap.is_empty state.relations -> compiler
  | None ->
      let path = FT.to_list (ft_of_original_module env.qualifier) in
      let schema = Schema.{ path; relations = state.relations } in
      let output = initialize_schema schema compiler.output in
      Atom.swap state.schemas (fun schemas -> schema :: schemas);
      { compiler with output }
  | Some _ ->
      Logger.simply_unreachable
        "Compiling a query for Sakura means the its preprocessor is defective";
      raise Exit
