let rec compile (expr : Ast.Expr.t) : Beam.Builder.Expr.t =
  let open Beam in
  match Location.strip_loc expr with
  | Binary bins ->
      bins
      |> FT.map
           (Fun.compose
              (function
                | Ast.Expr.Byte n -> Builder.byte n
                | Text t -> Builder.subbinary t)
              Location.strip_loc)
      |> Builder.binary
  | Variable var -> Builder.var var
  | Nil -> Builder.nil
  | Cons (h, t) -> Builder.cons (compile h) (compile t)
  | Functor ({ elements; _ } as f) when FT.size elements = 0 ->
      Builder.atom @@ Ast.Expr.extract_func_label f
  | Functor ({ elements; _ } as f) ->
      let name = Builder.atom @@ Ast.Expr.extract_func_label f in
      (* TODO: use finger trees in Builder *)
      Builder.tuple @@ FT.to_list (FT.cons (FT.map compile elements) name)
  | String str -> Builder.string str
  | Integer number -> Builder.int number
  | Float number -> Builder.float number
