include Types
open Shared.Preprocessor

let is_sakura_file filepath = Filename.extension filepath = ".skr"
let init_imports () = BatMap.String.empty

let parser_to_internal (declaration : Ast.ParserClause.decl) :
    string * Ast.Module.decl =
  ( Ast.Expr.extract_func_label declaration.head,
    { body = declaration.body; original_arg_list = declaration.head.elements }
  )

let preprocess_declaration
    ({ loc; content } : Ast.ParserClause.decl Location.with_location)
    declarations =
  let name, decl = parser_to_internal content in
  if not (FT.is_empty decl.body) then begin
    Logger.error loc "Sakura facts cannot have a body";
    raise Exit
  end;
  group_declaration name (Location.add_loc decl loc) declarations

let report_error_cases (directive_loc : Location.region)
    ((qualifiers, name) :
      string Location.with_location FT.t * string Location.with_location) : unit
    =
  match FT.front qualifiers with
  | None ->
      Logger.error directive_loc
        "Sakura directives should be qualified with a single 'sakura' atom"
  | Some (remaining, _) when FT.size remaining <> 0 ->
      Logger.error directive_loc
        "Sakura directives should be qualified with a single 'sakura' atom"
  | Some (_, qualifier) when qualifier.content <> "sakura" ->
      Logger.error qualifier.loc
        "Sakura directives should be qualified with a single 'sakura' atom"
  | Some (_, qualifier) ->
      Logger.error name.loc "Undefined Sakura directive";
      Logger.simply_error @@ "Available directives are: "
      ^ Types.formatted_supported_directives

let preprocess_directive :
    Types.directives recur ->
    Ast.ParserClause.directive ->
    Types.directives one_output =
 fun _recur (head, bodies) ->
  let preprocess_bodies
      (f : Ast.Module.multi_declaration_env -> Types.directives) =
    match FT.front bodies with
    | None ->
        Logger.error head.loc
          "Sakura-exclusive directives can only have one body";
        raise Exit
    | Some (remaining, _) when FT.size remaining <> 0 ->
        Logger.error head.loc
          "Sakura-exclusive directives can only have one body";
        raise Exit
    | Some (_, body) ->
        let open Location in
        f
        @@ FT.fold_left
             (fun acc { content; loc } ->
               match content with
               | Ast.ParserClause.QueryConjunction _ ->
                   Logger.error loc "Cannot have query inside Sakura directive";
                   raise Exit
               | Ast.ParserClause.Directive _ ->
                   Logger.error loc "Sakura directives are not nestable";
                   raise Exit
               | Declaration decl ->
                   let name, decl = parser_to_internal decl in
                   Shared.Preprocessor.group_declaration name
                     (Location.add_loc decl loc)
                     acc)
             BatMap.empty body.content
  in
  DialectSpecificDirective
    (if Ast.Expr.match_func head.content [ "sakura"; "substantial" ] then begin
       if not (FT.is_empty head.content.elements) then begin
         Logger.error head.loc "The substantial directive takes no arguments";
         raise Exit
       end;
       preprocess_bodies (fun env ->
           Substantial (Ast.Module.multi_declaration_env_to_declaration_env env))
     end
     else if Ast.Expr.match_func head.content [ "sakura"; "ephemeral" ] then
       preprocess_bodies (fun env -> Ephemeral env)
     else if Ast.Expr.match_func head.content [ "sakura"; "constraint" ] then
       preprocess_bodies (fun env -> Constraint env)
     else begin
       report_error_cases head.loc head.content.name;
       raise Exit
     end)

let preprocess_query (loc : Location.region)
    (_ : Ast.Expr.func Location.with_location FT.t)
    (_ : Types.directives Ast.Module.module_body) :
    Types.directives Ast.Module.module_body =
  Logger.error loc "Queries are not allowed in Sakura";
  raise Exit
