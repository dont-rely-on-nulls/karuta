include Types
open Shared.Preprocessor

let initial_mods = Fun.id
let init_imports () = BatMap.String.singleton "karuta" Location.dummy

let rename_arg ({ loc; _ } as expr : Ast.Expr.t) (counter : int) :
    Ast.Expr.func Location.with_location =
  let open Ast in
  let new_var = Location.add_loc (Expr.Variable (string_of_int counter)) loc in
  {
    content =
      {
        name =
          ( FT.singleton { Location.content = "karuta"; loc },
            { content = "eq"; loc } );
        elements = FT.of_list [ new_var; expr ];
      };
    loc;
  }

let renamer ({ head = { elements; _ }; body } : Ast.ParserClause.decl) :
    Ast.Module.decl =
  let arity = FT.size elements in
  let new_body =
    FT.fold_right
      (fun (counter, body') arg ->
        let to_append = rename_arg arg counter in
        (counter - 1, FT.cons body' to_append))
      (arity - 1, body)
      elements
    |> snd
    |> FT.map
       @@ Fun.compose
            (Fun.compose
               ( Location.fmap @@ function
                 | Ast.Expr.Functor f -> f
                 | _ ->
                     Logger.simply_unreachable
                       "This cannot be anything other than a functor";
                     raise Exit )
               (Ast.Expr.rename_vars
               @@
               let discards = ref 0 in
               function
               | "_" ->
                   let current_count = !discards in
                   (* The # character is forbidden by the grammar in variable
                      names, so we cannot collide with a name from the source
                      program.
                    *)
                   let new_name = "Discard#" ^ string_of_int current_count in
                   discards := current_count + 1;
                   new_name
               | name -> name))
            (Location.fmap (fun f -> Ast.Expr.Functor f))
  in
  { body = new_body; original_arg_list = elements }

let preprocess_declaration (decl : Ast.ParserClause.decl Location.with_location)
    (declarations : Ast.Module.multi_declaration_env) :
    Ast.Module.multi_declaration_env =
  let open Location in
  let renamed = { loc = decl.loc; content = renamer decl.content } in
  Shared.Preprocessor.group_declaration
    (Ast.Expr.extract_func_label decl.content.head)
    renamed declarations

let preprocess_directive :
    Types.directives recur ->
    Ast.ParserClause.directive ->
    Types.directives one_output =
 fun recur (head, bodies) ->
  let preprocess_beam () : directives =
    let signature =
      match (FT.size head.content.elements, FT.size bodies) with
      | 2, 1 ->
          Shared.Preprocessor.preprocess_inline_signature head.loc.filename
            recur (FT.head_exn bodies)
      | 3, 0 ->
          Shared.Preprocessor.preprocess_named_signature
            (FT.last_exn head.content.elements)
      | arg_count, body_count ->
          Logger.error head.loc
            "BEAM directive must have either 2 arguments and a body or 3 \
             arguments and no body.";
          Logger.simply_error @@ "Got " ^ string_of_int arg_count
          ^ " arguments and " ^ string_of_int body_count ^ " bodies.";
          if arg_count = 2 && body_count = 0 then
            Logger.simply_info
            @@ "This directive requires an undefined name, a list of directory \
                name strings, and either a signature name or an inline \
                signature, in that order.";
          if arg_count = 3 && body_count = 1 then
            Logger.simply_info
            @@ "You provided both a named signature and an inline signature; \
                remove one of them.";
          raise Exit
    in
    FT.head bodies
    |> Option.fold ~none:() ~some:(fun { Location.loc; _ } ->
        Logger.error loc "BEAM directive must have no bodies";
        raise Exit);
    Beam
      {
        name =
          (let ({ Location.loc; _ } as first) =
             FT.head_exn head.content.elements
           in
           Location.add_loc (Ast.Expr.extract_unqualified_atom first) loc);
        sources =
          (let ({ Location.loc; _ } as last) = FT.get head.content.elements 1 in
           last
           |> Ast.Expr.extract_list
                "Expected proper list of directory path strings" (function
                | { Location.content = String s; loc } -> Location.add_loc s loc
                | { loc; _ } ->
                    Logger.error loc "Directory must be a string";
                    raise Exit)
           |> Fun.flip Location.add_loc loc);
        signature;
      }
  in
  DialectSpecificDirective
    (if Ast.Expr.match_func head.content [ "beam" ] then preprocess_beam ()
     else (
       Logger.error head.loc "Unknown Karuta directive";
       raise Exit))

let preprocess_query (loc : Location.region)
    (calls : Ast.Expr.func Location.with_location FT.t)
    (module_ : Types.directives Ast.Module.module_body) :
    Types.directives Ast.Module.module_body =
  let open Ast in
  let open Location in
  { module_ with query = Some { content = calls; loc } }
