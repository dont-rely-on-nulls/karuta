let write_indented write n str = write @@ String.make n ' ' ^ str

let write_header write module_name directory =
  write "\n:- module[";
  write module_name;
  write "] {\n";
  write_indented write 2 ":- beam[";
  write module_name;
  write ", [";
  write @@ Serializer.escape_string directory;
  write "]].\n\n"

let karuta_exceptions = [ ("", 0) ]
let lfe_exceptions = [ ("LFE-EXPAND-EXPORTED-MACRO", 3) ]

let erlang_exceptions =
  [ ("__info__", 1); ("module_info", 0); ("module_info", 1) ]

let elixir_exceptions = []
let gleam_exceptions = []

let exceptions =
  let folder = Fun.flip BatSet.add in
  [
    karuta_exceptions;
    lfe_exceptions;
    erlang_exceptions;
    elixir_exceptions;
    gleam_exceptions;
  ]
  |> List.concat
  |> List.fold_left folder BatSet.empty

let write_args write n =
  write "[";
  let rec loop i =
    if i = 0 then write "Out"
    else (
      write @@ "Arg" ^ string_of_int (n - i) ^ ", ";
      loop (i - 1))
  in
  loop n;
  write "]"

let write_predicate write module_name name n =
  let pure_name = Location.strip_loc name in
  if not (BatSet.mem (pure_name, n) exceptions) then (
    write_indented write 2 pure_name;
    write_args write n;
    write @@ " :- " ^ module_name ^ ":" ^ pure_name;
    write_args write n;
    write ".\n\n")

let bind_one_function write module_name current : unit =
  match current with
  | {
   Location.content = Ast.Expr.Functor { name = qualifiers, name; elements };
   _;
  } ->
      if FT.is_empty qualifiers && FT.size elements = 1 then (
        match FT.head_exn elements with
        | { content = Ast.Expr.Integer n; _ } ->
            write_predicate write module_name name n
        | _ ->
            Logger.simply_error "Expecting arity integer and got something else";
            raise Exit)
      else (
        Logger.simply_error "Unexpected parsed function description";
        raise Exit)
  | _ ->
      Logger.simply_unreachable @@ "Could not parse a function name from "
      ^ module_name;
      raise Exit

let bind_one output_path out file =
  Logger.in_file file @@ fun () ->
  let module_name = Module_name.of_filepath file in
  let directory = Filename.dirname file in
  Logger.simply_info @@ "Generating bindings for " ^ module_name ^ "...";
  let write = BatIO.nwrite out in
  write_header write module_name directory;
  let rec write_exports = function
    | { Location.content = Ast.Expr.Cons (current, next); _ } ->
        bind_one_function write module_name current;
        write_exports next
    | { content = Ast.Expr.Nil; _ } -> write "}.\n\n"
    | _ ->
        (* TODO: check for functor with error label. I *)
        (* 'error'['beam_lib', 'file_error'[[107, 97, 114, 117, 116, 97, 46, 98, 101, 97, 109], 'enoent']] *)
        Logger.simply_unreachable "Generating bindings failed unexpectedly!";
        raise Exit
  in
  Posix.run_process
    [|
      "erl";
      "-pa";
      "./" ^ output_path;
      "-noinput";
      "-eval";
      "io:format(\"~ts~n\", [kanren:'pretty-print-term'(maybe {ok, {_, \
       [{exports, Exports}]}} ?= beam_lib:chunks(\"" ^ file
      ^ "\", [exports]), Exports end)])";
      "-s";
      "erlang";
      "halt";
    |]
  |> Parser.one_expr file |> write_exports
