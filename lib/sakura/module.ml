include Types
module Preprocessor = Preprocessor

let compile_directive = Directive.compile
let compile_declaration = Declaration.compile
let compile_query = Query.compile
let binding_directives externals imports _ = (externals, imports)
