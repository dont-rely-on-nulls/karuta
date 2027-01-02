module type BACKEND = sig
  val compile_relation :
    qualifier:string FT.t * string ->
    Ast.head ->
    Types.relation_signature ->
    Shared.Compiler.Form.t * Shared.Compiler.Form.t

  val initialize_schema :
    Types.Schema.t -> Shared.Compiler.forms -> Shared.Compiler.forms

  val run : Types.Schema.t FT.t -> Executable.runner
end

module Make (Backend : BACKEND) = struct
  include Shared.Compiler.Make (struct
    include Types
    module Preprocessor = Preprocessor

    let compile_directive =
      Directive.compile ~compile_relation:Backend.compile_relation

    let compile_declaration = Declaration.compile

    let compile_query =
      Query.compile ~initialize_schema:Backend.initialize_schema
  end)

  let prepare ~root_module persist files =
    if BatSet.String.is_empty files then
      (BatMap.String.empty, Executable.default_runner)
    else
      let state, files = compile_files persist files BatMap.String.empty in
      (* Force all modules before reading the schemas collected during compilation *)
      let compile_module =
        Location.fmap (fun file ->
            match Lazy.force file with
            | None -> raise Exit (* FIXME *)
            | Some m -> Shared.Compiler.Module m)
      in
      let modules = BatMap.String.map compile_module files in
      let db =
        Shared.Compiler.builtin_module ~name:root_module ~predicates:[] ~modules
        |> Location.fmap (Fun.compose Lazy.from_val Option.some)
      in
      let run =
        let schemas = Atomic.get state.schemas in
        if FT.is_empty schemas then Executable.default_runner
        else Backend.run schemas
      in
      (BatMap.String.singleton root_module db, run)
end
