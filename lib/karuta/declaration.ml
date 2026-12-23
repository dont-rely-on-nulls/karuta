open Types

let flat_module_name (path : string list) =
  let concat_segments l r = l ^ Module_name.separator ^ r in
  match path with
  | [] -> ""
  | head :: tail -> List.fold_left concat_segments head tail

let rec compile_expr (expr : Ast.Expr.t) : Beam.Builder.Expr.t =
  let open Beam in
  match Location.strip_loc expr with
  | Binary bins ->
      bins
      |> FT.map
           (Fun.compose
              (function
                | Ast.Expr.Byte n -> Builder.byte n | Text t -> Builder.string t)
              Location.strip_loc)
      |> Builder.binary
  | Variable var -> Builder.var var
  | Nil -> Builder.nil
  | Cons (h, t) -> Builder.cons (compile_expr h) (compile_expr t)
  | Functor ({ elements; _ } as f) when FT.size elements = 0 ->
      Builder.atom @@ Ast.Expr.extract_func_label f
  | Functor ({ elements; _ } as f) ->
      let name = Builder.atom @@ Ast.Expr.extract_func_label f in
      (* TODO: use finger trees in Builder *)
      Builder.tuple @@ FT.to_list (FT.cons (FT.map compile_expr elements) name)
  | String str -> str |> Builder.string |> FT.singleton |> Builder.binary
  | Integer number -> Builder.int number
  | Float number -> Builder.float number

let call_with_fresh (name : string) expr =
  let open Beam in
  Ukanren.call_with_fresh @@ Builder.lambda [ name ] expr

let compile_single_body ({ env; _ } as compiler : state Shared.Compiler.t)
    ({ content; _ } : Ast.Module.decl Location.with_location) :
    Beam.Builder.Expr.t =
  let open Beam in
  let open Location in
  (* TODO: We should use locations when calling Beam helpers. They don't use
           locations yet, hence they are not being sent as arguments *)
  let make_function { content = { Ast.Expr.name; elements } as call; loc } =
    match Shared.Lookup.predicate compiler.env name (FT.size elements) with
    | `Undefined _ -> raise Exit
    | `UnexpectedSignature loc ->
        Logger.error loc "Expected module name but found a signature instead";
        raise Exit
    | `Ok { original_module; kind = Predicate; _ }
      when original_module = env.qualifier ->
        let args = FT.map compile_expr elements in
        Builder.call (Builder.atom @@ Ast.Expr.extract_func_label call)
        @@ FT.to_list args
    | `Ok { original_module; kind; _ } -> (
        let args = FT.map compile_expr elements in
        let _, { content = fun_name; _ } = name in
        let predicate_module () =
          original_module |> Shared.Compiler.ft_of_original_module |> FT.to_list
          |> flat_module_name |> Builder.atom
        in
        match kind with
        | Predicate ->
            Builder.call_with_module (predicate_module ())
              (Builder.atom fun_name) (FT.to_list args)
        | BEAM_Function -> (
            match FT.rear args with
            | None ->
                Logger.simply_unreachable
                  "Predicates derived from BEAM functions must have at least \
                   one argument";
                raise Exit
            | Some (inputs, output) ->
                Builder.funn
                @@ Builder.lambda [ "state" ]
                     [
                       Builder.call
                         (Builder.call_with_module (Builder.atom "karuta")
                            (Builder.atom "eq")
                            [
                              output;
                              Builder.call_with_module (predicate_module ())
                                (Builder.atom fun_name)
                                (FT.to_list
                                @@ FT.map
                                     (fun i ->
                                       Builder.call_with_module
                                         (Builder.atom "kanren")
                                         (Builder.atom "deref-all")
                                         [ Builder.var "state"; i ])
                                     inputs);
                            ])
                         [ Builder.var "state" ];
                     ]))
  in
  content.body |> FT.map make_function |> FT.to_list |> Ukanren.conj

let compile_declaration_bodies
    ({ state; env; _ } as compiler : state Shared.Compiler.t)
    (clauses : Ast.Module.decl Location.with_location FT.t) =
  if FT.is_empty clauses then (
    Logger.simply_unreachable "Predicates must have at least one body";
    raise Exit)
  else
    let open Beam in
    let compile_one
        ({ content; _ } as body : Ast.Module.decl Location.with_location) :
        Builder.Expr.t =
      let find_variables call =
        Shared.Preprocessor.find_variables (Functor call)
      in
      let vars =
        content.body
        |> FT.map (Fun.compose find_variables Location.strip_loc)
        |> FT.fold_left BatSet.union BatSet.empty
        |> BatSet.filter (fun name ->
            Str.string_match (Str.regexp "^[A-Z]") name 0)
      in
      let body = compile_single_body compiler body in
      BatSet.fold (fun var body -> call_with_fresh var [ body ]) vars body
    in
    clauses |> FT.map compile_one |> FT.to_list |> Ukanren.disj

let compile ({ name; arity } : Ast.head)
    ((first_clause, remaining_clauses) :
      Ast.Module.decl Location.with_location
      * Ast.Module.decl Location.with_location FT.t)
    ({ env; _ } as compiler : state Shared.Compiler.t) : state Shared.Compiler.t
    =
  let declaration =
    let args =
      if arity = 0 then []
      else List.map string_of_int @@ BatList.range 0 `To (arity - 1)
    in
    Beam.Builder.single_function_declaration name
      (List.map (fun v -> Beam.Builder.Pattern.Variable v) args)
      [
        compile_declaration_bodies compiler
          (FT.cons remaining_clauses first_clause);
      ]
  in
  let export = Beam.Builder.Attribute.export [ (name, arity) ] in
  {
    compiler with
    output = FT.cons (FT.snoc compiler.output declaration) export;
  }
