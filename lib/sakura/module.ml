module type BACKEND = sig
  val compile_relation :
    qualifier: string FT.t * string ->
    Ast.head ->
    Types.relation_signature ->
    Shared.Compiler.Form.t * Shared.Compiler.Form.t
end

module Make (Backend : BACKEND) =
  Shared.Compiler.Make (struct
      include Types
      module Preprocessor = Preprocessor
      let compile_directive =
        Directive.compile ~compile_relation:Backend.compile_relation
      let compile_declaration = Declaration.compile
      let compile_query = Query.compile
    end)
