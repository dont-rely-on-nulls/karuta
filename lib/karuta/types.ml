type state = unit

type directives =
  | Beam of {
      name : string Location.with_location;
      sources : string Location.with_location FT.t Location.with_location;
      signature : directives Ast.Module.signature_ref Location.with_location;
    }

let init_state = Fun.id
