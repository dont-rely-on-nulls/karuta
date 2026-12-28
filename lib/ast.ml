module type EXPR = sig
  type t
  type base
  type func
  type func_label

  val extract_variable : t -> string
  val extract_unqualified_atom : t -> string
  val is_functor : t -> bool
end

type head = { name : string; arity : int } [@@deriving show, ord]
type imports = Location.region BatMap.String.t

module ModuleF (Expr : EXPR) = struct
  type query = Expr.func Location.with_location FT.t Location.with_location

  type declaration = head * decl Location.with_location

  and multi_declaration =
    head * (decl Location.with_location * decl Location.with_location FT.t)

  and multi_declaration_env =
    ( head,
      decl Location.with_location * decl Location.with_location FT.t )
    BatMap.t

  and declaration_env = (head, decl Location.with_location) BatMap.t

  and 'directives signature_body = {
    declarations : declaration_env;
    directives : 'directives directive Location.with_location FT.t;
  }

  and 'directives signature_ref =
    | Named of Expr.func_label
    | Inlined of 'directives signature_body

  and 'directives directive =
    | Module of 'directives module_body
    | Signature of {
        name : string Location.with_location;
        body : 'directives signature_body;
      }
    | DialectSpecific of 'directives

  and 'directives module_body = {
    name : string Location.with_location;
    signature : 'directives signature_ref Location.with_location option;
    declarations : multi_declaration_env;
    directives : 'directives directive Location.with_location FT.t;
    imports : imports;
    query : query option;
  }

  and decl = {
    body : Expr.func Location.with_location FT.t;
    original_arg_list : Expr.t FT.t;
  }

  and 'directives t = 'directives module_body Location.with_location

  let signature_populated (s : 'directives signature_body) : bool =
    not (FT.is_empty s.directives && BatMap.is_empty s.declarations)

  let multi_declaration_env_to_declaration_env
      (multi_declaration_env : multi_declaration_env) : declaration_env =
    BatMap.map
      (fun (lhs, rhs) ->
        if FT.is_empty rhs then lhs
        else (
          Logger.simply_error
          @@ "This declaration must have only one body, but you have "
          ^ string_of_int (FT.size rhs + 1);
          Logger.error Location.(lhs.loc) "First definition here";
          FT.iter
            (fun { Location.loc; _ } ->
              Logger.error loc "Extra definition here")
            rhs;
          raise Exit))
      multi_declaration_env
end

module Expr = struct
  type func_label =
    string Location.with_location FT.t * string Location.with_location

  let compare_func_label ((lhs_qualifier, lhs_name) : func_label)
      ((rhs_qualifier, rhs_name) : func_label) : int =
    let compare_segment =
     fun (lhs : string Location.with_location)
         (rhs : string Location.with_location) ->
      String.compare lhs.content rhs.content
    in
    match FT.compare compare_segment lhs_qualifier rhs_qualifier with
    | 0 -> compare_segment lhs_name rhs_name
    | n -> n

  type binary_element = Byte of int | Text of string

  let byte n = Byte n
  let text n = Text n

  type func = { name : func_label; elements : t FT.t }

  and base =
    | Variable of string
    | Functor of func
    | Integer of int
    | Float of float
    | String of string
    | Binary of binary_element Location.with_location FT.t
    | Nil
    | Cons of t * t

  and t = base Location.with_location

  let rec rename_vars f =
    Location.fmap (function
      | Variable name -> Variable (f name)
      | Functor ({ elements } as func) ->
          Functor { func with elements = FT.map (rename_vars f) elements }
      | (Binary _ | Nil | String _ | Integer _ | Float _) as atomic -> atomic
      | Cons (lhs, rhs) -> Cons (rename_vars f lhs, rename_vars f rhs))

  let on f2 f1 v1 v2 = f2 (f1 v1) (f1 v2)

  let compare_func lhs rhs : int =
    match on Int.compare FT.size lhs.elements rhs.elements with
    | 0 -> compare_func_label lhs.name rhs.name
    | n -> n

  let atom : func_label -> func = fun name -> { name; elements = FT.empty }

  let func : func_label -> t FT.t -> func =
   fun name elements -> { name; elements }

  let func_label_of_string : string Location.with_location -> func_label =
   fun s -> (FT.empty, s)

  let functorr f = Functor f
  let integer i = Integer i
  let float i = Float i
  let string i = String i
  let variable v = Variable v
  let binary v = Binary v

  let extract_list : string -> (t -> 'a) -> t -> 'a FT.t =
   fun error_msg extract_nested ->
    let rec loop acc = function
      | { Location.content = Nil; _ } -> acc
      | { content = Cons (elem, tail); _ } ->
          loop (FT.snoc acc (extract_nested elem)) tail
      | { loc; _ } ->
          Logger.error loc error_msg;
          raise Exit
    in
    loop FT.empty

  let extract_variable : t -> string = function
    | { content = Variable name; _ } -> name
    | _ ->
        Logger.simply_error "Trying to extract a variable wrongly";
        raise Exit

  let extract_qualified_func_label :
      func -> string Location.with_location * string Location.with_location =
   fun func ->
    let qualifiers, name = func.name in
    match FT.front qualifiers with
    | None ->
        Logger.error name.loc "Expected functor to have a qualified label";
        raise Exit
    | Some (remaining, qualifier) when FT.is_empty remaining -> (qualifier, name)
    | Some (_, qualifier) ->
        Logger.error qualifier.loc "Expected functor to have a single qualifier";
        raise Exit

  let func_label : func -> string = function
    | { name = _, name; _ } -> name.content

  let match_func : func -> string list -> bool =
   fun func to_compare ->
    let names, name = func.name in
    FT.mattch ( = )
      (FT.snoc (FT.map Location.strip_loc names) name.content)
      to_compare

  let extract_func_label : func -> string =
   fun func ->
    let qualifiers, name = func.name in
    match FT.front qualifiers with
    | None -> name.content
    | Some (_, first_segment) ->
        Logger.error first_segment.loc
          "Expected functor to have an unqualified label";
        raise Exit

  let get_functor_label : t -> func_label = function
    | { content = Functor f; _ } -> f.name
    | _ ->
        Logger.simply_error "Trying to get a functor label out of a non-functor";
        raise Exit

  let extract_functor_label : t -> string = function
    | { content = Functor f; _ } -> extract_func_label f
    | _ ->
        Logger.simply_error
          "Trying to extract a functor label out of a non-functor";
        raise Exit

  let extract_unqualified_atom : t -> string =
   fun { content; loc } ->
    match content with
    | Functor func -> (
        let qualifiers, unqualified_name = func.name in
        match FT.front qualifiers with
        | None when FT.is_empty func.elements -> unqualified_name.content
        | None ->
            Logger.error loc "Expected unqualified atom and it has arguments";
            raise Exit
        | Some _ ->
            Logger.error loc "Expected unqualified atom and it is qualified";
            raise Exit)
    | _ ->
        Logger.error loc "Expected unqualified atom";
        raise Exit

  let first_functor_atom_arg : t -> string =
   fun { content; loc } ->
    match content with
    | Functor func -> (
        match FT.front func.elements with
        | None ->
            Logger.error loc
              "Tried to extract first functor atom argument from an atom";
            raise Exit
        | Some (_, first) -> extract_unqualified_atom first)
    | _ ->
        Logger.error loc
          "Tried to extract first functor atom argument from a non Functor";
        raise Exit

  let is_functor : t -> bool = function
    | { content = Functor _; _ } -> true
    | _ -> false

  let is_variable : t -> bool = function
    | { content = Variable _; _ } -> true
    | _ -> false

  let is_underscore : t -> bool =
    Fun.compose
      (function Variable "_" -> true | _ -> false)
      Location.strip_loc
end

module ParserClauseF (Expr : EXPR) = struct
  type base =
    | Declaration of decl
    | QueryConjunction of Expr.func Location.with_location FT.t
    | Directive of directive

  and directive =
    Expr.func Location.with_location * t FT.t Location.with_location FT.t

  and t = base Location.with_location
  and decl = { head : Expr.func; body : Expr.func Location.with_location FT.t }

  let query q = QueryConjunction q
  let declaration d = Declaration d
  let directive (header, bodies) = Directive (header, bodies)

  let is_decl : t -> bool = function
    | { content = Declaration _; _ } -> true
    | _ -> false
end

module Module = ModuleF (Expr)
module ParserClause = ParserClauseF (Expr)
