let write_indented write n str = write @@ String.make n ' ' ^ str

let quote_atom (name : string) : string =
  let is_plain_character = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let is_plain =
    name <> ""
    && BatChar.is_lowercase name.[0]
    && String.for_all is_plain_character name
  in
  if is_plain then name else "'" ^ name ^ "'"

let write_header write module_name directory =
  write "\n:- module[";
  write @@ quote_atom module_name;
  write "] {\n";
  write_indented write 2
    "% BEAM functions are imported as predicates with an extra argument for \
     the output\n";
  write_indented write 2 ":- beam[";
  write @@ quote_atom module_name;
  write ", [";
  write @@ Serializer.escape_string directory;
  write "]] {\n"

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

type args_mode = Named | Ignored

let write_args mode write n =
  write "[";
  let rec loop i =
    if i = 0 then write @@ match mode with Named -> "Out" | Ignored -> "_"
    else (
      write
      @@ (match mode with
        | Named -> "Arg" ^ string_of_int (n - i)
        | Ignored -> "_")
      ^ ", ";
      loop (i - 1))
  in
  loop n;
  write "]"

let write_predicate mode write module_name name n =
  let pure_name = Location.strip_loc name in
  if not (BatSet.mem (pure_name, n) exceptions) then (
    let quoted_name = quote_atom pure_name in
    write_indented write
      (match mode with Named -> 2 | Ignored -> 4)
      quoted_name;
    write_args mode write n;
    if mode = Named then (
      write @@ " :- " ^ quote_atom module_name ^ ":" ^ quoted_name;
      write_args mode write n);
    write ".\n";
    if mode = Named then write "\n")

let bind_one_function mode write module_name current : unit =
  match current with
  | {
   Location.content = Ast.Expr.Functor { name = qualifiers, name; elements };
   _;
  } ->
      if FT.is_empty qualifiers && FT.size elements = 1 then (
        match FT.head_exn elements with
        | { content = Ast.Expr.Integer n; _ } ->
            write_predicate mode write module_name name n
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
  if not @@ Sys.file_exists file then (
    Logger.simply_error @@ "BEAM file does not exist: " ^ file;
    raise Exit);
  Logger.in_file file @@ fun () ->
  let module_name = Module_name.of_filepath file in
  let directory = Filename.dirname file in
  Logger.simply_info @@ "Generating bindings for " ^ module_name ^ "...";
  let write = BatIO.nwrite out in
  write_header write module_name directory;
  let rec fold_cons mode final = function
    | { Location.content = Ast.Expr.Cons (current, next); _ } ->
        bind_one_function mode write module_name current;
        fold_cons mode final next
    | { content = Ast.Expr.Nil; _ } -> final ()
    | _ ->
        (* TODO: check for functor with error label. I *)
        (* 'error'['beam_lib', 'file_error'[[107, 97, 114, 117, 116, 97, 46, 98, 101, 97, 109], 'enoent']] *)
        Logger.simply_unreachable "Generating bindings failed unexpectedly!";
        raise Exit
  in
  let write_exports = fold_cons Named (fun () -> write "}.\n") in
  let write_signature =
    fold_cons Ignored (fun () -> write_indented write 2 "}.\n\n")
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
  |> Parser.one_expr file
  |> fun expr ->
  write_signature expr;
  write_exports expr
