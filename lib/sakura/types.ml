type directives =
  | Persisted of Ast.Module.declaration_env
  | Ephemeral of Ast.Module.multi_declaration_env
  | Constraint of Ast.Module.multi_declaration_env
[@@deriving strip_payload]

let supported_directives =
  BatSet.String.of_list
    (List.map
       (Fun.compose String.lowercase_ascii show_directive)
       all_of_directive)

let formatted_supported_directives =
  String.concat ", "
  @@ List.map (fun directive_str -> "'" ^ directive_str ^ "'")
  @@ BatSet.String.to_list supported_directives

(* Attributes are untyped for now. The signature preserves declaration order
   for positional calls. Facts associate values with attribute names. *)
type argument_type = Any

type relation_signature = {
  types : argument_type BatMap.String.t;
  order : string FT.t;
}

type fact = Ast.Expr.t BatMap.String.t
type relation = { signature : relation_signature; facts : fact BatSet.t }
type relations = relation Shared.Compiler.PredicateMap.t

module Schema = struct
  type t = { path : string FT.t; relations : relations }
end

type state = {
  relations : relations;
  schemas : Schema.t FT.t Atomic.t (* Should this really be a sequence?  *);
}

let init_state () =
  {
    relations = Shared.Compiler.PredicateMap.empty;
    schemas = Atomic.make FT.empty;
  }
