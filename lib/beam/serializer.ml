open Abstract_format
open Core.Form (Core.Erlang)
module Expr = Expr
module Clause = Clause
module Pattern = Pattern
module Guard = Guard

let erlang_keywords =
  BatSet.String.of_list
    [
      "after";
      "and";
      "andalso";
      "band";
      "begin";
      "bnot";
      "bor";
      "bsl";
      "bsr";
      "bxor";
      "case";
      "catch";
      "cond";
      "div";
      "else";
      "end";
      "fun";
      "if";
      "let";
      "maybe";
      "not";
      "of";
      "or";
      "orelse";
      "receive";
      "rem";
      "try";
      "when";
      "xor";
    ]

let escape_atom (name : string) : string =
  (* TODO: actually escape the atom *)
  let is_plain_character = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let is_plain =
    name <> ""
    && (not (BatSet.String.mem name erlang_keywords))
    && BatChar.is_lowercase name.[0]
    && String.for_all is_plain_character name
  in
  if is_plain then name else "'" ^ name ^ "'"

(* TODO: double-check OCaml vs BEAM escapes,
   or maybe try to get rid of escape_string altogether. *)
let escape_string s = "\"" ^ BatString.escaped s ^ "\""
let comma_separated_list f l = "[" ^ String.concat "," (List.map f l) ^ "]"

module Expression = struct
  (* TODO: line numbers shouldn't all be 1 *)
  let string_of_tuple (string_of_content : 'a -> string) (contents : 'a list) =
    "{tuple,1," ^ comma_separated_list string_of_content contents ^ "}"

  let rec string_of_clause ({ body; patterns; guards } : Clause.clause) =
    "{clause,1,"
    ^ comma_separated_list string_of_pattern patterns
    ^ ","
    ^ comma_separated_list string_of_guard guards
    ^ ","
    ^ comma_separated_list to_string body
    ^ "}"

  and string_of_pattern (pattern : Pattern.t) =
    match pattern with
    | Literal lit -> string_of_literal lit
    | Variable name -> string_of_var name
    | Tuple contents -> string_of_tuple string_of_pattern contents
    | Wildcard -> string_of_var "_"
    | Bitstring _ | Compound _ | Cons _ | Map _ | BinaryOp _ | UnaryOp _
    | Record _ | Universal ->
        "TODO"

  and string_of_literal (lit : Primitives.literal) =
    match lit with
    | Atom name -> "{atom,1," ^ escape_atom name ^ "}"
    | Float f ->
        "{float,1," ^ string_of_float f ^ "0}"
        (* string_of_float doesn't print a trailing zero when there's no decimal part, but the BEAM expects that *)
    | Integer i -> "{integer,1," ^ string_of_int i ^ "}"
    | String s -> "{string,1," ^ escape_string s ^ "}"
    | Nil -> "{nil,1}"

  and string_of_guard (guard : Guard.t) =
    match guard with
    | Literal lit -> string_of_literal lit
    | Variable name -> string_of_var name
    | Tuple contents -> string_of_tuple string_of_guard contents
    | Bitstring _ | Cons _ | Function _ | Map _ | BinaryOp _ | UnaryOp _
    | Record _ | GExpr _ | GConj _ | GDisj _ ->
        "TODO"

  and string_of_var (name : string) = "{var,1," ^ escape_atom name ^ "}"

  and string_of_maybe maybe_expr =
    let open Expr in
    match maybe_expr with
    | MaybeBind (pattern, expr) ->
        "{maybe_match,1," ^ string_of_pattern pattern ^ "," ^ to_string expr
        ^ "}"
    | Expr expr -> to_string expr

  and to_string (e : Expr.t) : string =
    match e with
    | Literal lit -> string_of_literal lit
    | Fun func -> (
        match func with
        | CallWithModule (module_name, function_name, args) ->
            "{call,1,{remote,1," ^ to_string module_name ^ ", "
            ^ to_string function_name ^ "},"
            ^ comma_separated_list to_string args
            ^ "}"
        | Lambda clauses ->
            "{'fun',1,{clauses,"
            ^ comma_separated_list string_of_clause clauses
            ^ "}}"
        | Reference (name, arity) ->
            "{'fun',1,{function," ^ escape_atom name ^ "," ^ string_of_int arity
            ^ "}}"
        | ReferenceWithModule (module_name, name, arity) ->
            "{'fun',1,{function,{atom,1," ^ escape_atom module_name
            ^ "},{atom,1" ^ escape_atom name ^ "}," ^ string_of_int arity ^ "}}"
        | Call (f, args) ->
            "{call,1," ^ to_string f ^ ","
            ^ comma_separated_list to_string args
            ^ "}"
        | Named (name, clauses) ->
            "{named_fun,1," ^ escape_atom name ^ ","
            ^ comma_separated_list string_of_clause clauses
            ^ "}")
    | Tuple contents -> string_of_tuple to_string contents
    | Map (MapCreation entries) ->
        "{map,1,"
        ^ comma_separated_list
            (fun (k, v) ->
              "{map_field_assoc,1," ^ to_string k ^ "," ^ to_string v ^ "}")
            entries
        ^ "}"
    | Map (Update (base, entries)) ->
        "{map,1," ^ to_string base ^ ","
        ^ comma_separated_list
            (fun (tag, k, v) ->
              "{map_field_"
              ^ (match tag with Expr.Exact -> "exact" | Expr.Assoc -> "assoc")
              ^ ",1," ^ to_string k ^ "," ^ to_string v ^ "}")
            entries
        ^ "}"
    | Cons (lhs, rhs) -> "{cons,1," ^ to_string lhs ^ "," ^ to_string rhs ^ "}"
    | BinaryOp (op, lhs, rhs) ->
        "{op,1,'"
        ^ Primitives.string_of_binary_op op
        ^ "', " ^ to_string lhs ^ "," ^ to_string rhs ^ "}"
    | UnaryOp (op, rand) ->
        "{op,1,'"
        ^ Primitives.string_of_unary_op op
        ^ "', " ^ to_string rand ^ "}"
    | Variable name -> string_of_var name
    | Maybe exprs ->
        "{'maybe',1," ^ comma_separated_list string_of_maybe exprs ^ "}"
    | MaybeElse (exprs, else_clauses) ->
        "{'maybe',1,"
        ^ comma_separated_list string_of_maybe exprs
        ^ ", {'else',1,"
        ^ comma_separated_list string_of_clause else_clauses
        ^ "}}"
    | Match (patt, expr) ->
        "{'match',1," ^ string_of_pattern patt ^ "," ^ to_string expr ^ "}"
    | Bitstring elements ->
        "{bin, 1, "
        ^ comma_separated_list string_of_binary_element (FT.to_list elements)
        ^ "}"
    | Comprehension _ | Block _ | Case _ | Catch _ | If _ | Receive _ | Record _
    | Try _ ->
        Logger.simply_unreachable "Serialization not implemented for this type";
        raise Exit

  and string_of_binary_element { value; size; type_specifier } =
    "{bin_element, 1, " ^ to_string value ^ ", "
    ^ Option.fold size ~none:"default" ~some:to_string
    ^ ", "
    ^ comma_separated_list
        (function
          | Expr.Binary -> "binary"
          | Expr.Integer -> "integer"
          | Expr.Utf8 -> "utf8")
        type_specifier
    ^ "}"
end

module Attribute = struct
  let to_string (attr : t) : string =
    match attr with
    | ExportAttr exports ->
        "{attribute,1,export,"
        ^ comma_separated_list
            (fun (name, arity) ->
              "{" ^ escape_atom name ^ "," ^ string_of_int arity ^ "}")
            exports
        ^ "}"
    | ImportAttr (module_name, imports) ->
        "{attribute,1,import,{" ^ escape_atom module_name ^ ","
        ^ comma_separated_list
            (fun (name, arity) ->
              "{" ^ escape_atom name ^ "," ^ string_of_int arity ^ "}")
            imports
        ^ "}}"
    | ModuleAttr name -> "{attribute,1,module," ^ escape_atom name ^ "}"
    | FileAttr (filename, line) ->
        "{attribute,1,file,{" ^ escape_string filename ^ ","
        ^ string_of_int line ^ "}}"
    | Eof line -> "{eof," ^ string_of_int line ^ "}"
    | Function { name; arity; clauses } ->
        "{function,1," ^ escape_atom name ^ "," ^ string_of_int arity ^ ","
        ^ comma_separated_list Expression.string_of_clause clauses
        ^ "}"
    | _ ->
        Logger.simply_unreachable "TODO";
        raise Exit
end
