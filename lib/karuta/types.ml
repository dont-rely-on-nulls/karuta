type inner_state = { beam_paths : Location.region BatMap.String.t }
type state = inner_state Atomic.t

let init_state () = Atomic.make { beam_paths = BatMap.String.empty }

type directives =
  | Beam of {
      name : string Location.with_location;
      sources : string Location.with_location FT.t Location.with_location;
      signature : directives Ast.Module.signature_ref Location.with_location;
    }
