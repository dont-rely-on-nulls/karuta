type directives =
  | Substantial of Ast.Module.declaration_env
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

(* Source columns are untyped for now. Keep the order of the signature for
   positional calls, and the names on each fact for named-tuple backends. *)
type argument_type = Any | String
type relation_signature = (string * argument_type) list
type fact = Ast.Expr.t BatMap.String.t
type relation = { signature : relation_signature; facts : fact list }
type relations = relation Shared.Compiler.PredicateMap.t

module Schema = struct
  type t = { path : string list; relations : relations }
end

type state = { relations : relations; schemas : Schema.t list Atomic.t }

let init_state () =
  { relations = Shared.Compiler.PredicateMap.empty; schemas = Atomic.make [] }
