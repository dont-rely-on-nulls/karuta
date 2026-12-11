(* Confirmed defects, grouped by the compiler stage that owns them. [holds]
   states the correct behaviour, so each case fails until its defect is fixed. *)

type stage = Parser | Location | Serializer | Logger

let stage_name = function
  | Parser -> "parser"
  | Location -> "location"
  | Serializer -> "serializer"
  | Logger -> "logger"

type finding = { stage : stage; defect : string; holds : unit -> bool }

let to_test_case { defect; holds; _ } =
  Alcotest.test_case defect `Quick @@ fun () ->
  if not (holds ()) then Alcotest.failf "Defect: %s" defect

module Logger = Lib.Logger

let parse source =
  Logger.in_file "defect.krt" @@ fun () ->
  Logger.with_min_level Logger.Level.Unreachable @@ fun () ->
  Lib.Parser.parse "defect.krt" source

(* Syntax errors must raise [Exit]; any other exception is a crash. *)
let rejects_cleanly source =
  match parse source with
  | _ -> true
  | exception Exit -> true
  | exception _ -> false

(* The float in [p[<literal>].], as the parser read it. *)
let parsed_float literal =
  let open Lib.Ast in
  match BatFingerTree.to_list (parse ("p[" ^ literal ^ "].")) with
  | [ { content = ParserClause.Declaration { head; _ }; _ } ] -> (
      match BatFingerTree.to_list head.elements with
      | [ { content = Expr.Float f; _ } ] -> Some f
      | _ -> None)
  | _ -> None

let reads_as_ocaml literal =
  parsed_float literal = Some (float_of_string literal)

let serialize literal = Lib.Beam.Serializer.Expression.string_of_literal literal

(* Erlang float syntax requires a dot before any exponent. *)
let erlang_float = Str.regexp {|^-?[0-9]+\.[0-9]+\([eE][-+]?[0-9]+\)?$|}

let float_round_trips f =
  let text = serialize (Float f) in
  let payload = String.sub text 9 (String.length text - 10) in
  Str.string_match erlang_float payload 0 && float_of_string payload = f

(* Decodes a quoted Erlang literal, accepting only [\\] and an escaped quote;
   [None] means Erlang would read different characters. *)
let erlang_unquote quote text =
  let n = String.length text in
  let buf = Buffer.create n in
  let rec go i =
    if i = n - 1 then Some (Buffer.contents buf)
    else
      match text.[i] with
      | '\\' when i + 2 < n && (text.[i + 1] = '\\' || text.[i + 1] = quote) ->
          Buffer.add_char buf text.[i + 1];
          go (i + 2)
      | '\\' -> None
      | c when c = quote -> None
      | c ->
          Buffer.add_char buf c;
          go (i + 1)
  in
  if n >= 2 && text.[0] = quote && text.[n - 1] = quote then go 1 else None

(* [prefix] is the tuple head before the quoted payload, e.g. "{atom,1,". *)
let quoted_round_trips quote prefix literal value =
  let text = serialize literal in
  let p = String.length prefix in
  erlang_unquote quote (String.sub text p (String.length text - p - 1))
  = Some value

let findings : finding list =
  [
    {
      stage = Parser;
      defect = "integer literal wider than max_int crashes";
      holds = (fun () -> rejects_cleanly "p[99999999999999999999].");
    };
    {
      stage = Parser;
      defect = "negative decimal adds its fraction instead of subtracting";
      holds = (fun () -> reads_as_ocaml "-1.5" && reads_as_ocaml "-0.25");
    };
    {
      stage = Parser;
      defect = "decimals are rounded differently from float_of_string";
      holds = (fun () -> reads_as_ocaml "1.87" && reads_as_ocaml "1.38664");
    };
    {
      stage = Location;
      defect = "plus_str miscounts the column after a multi-line string";
      holds =
        (fun () ->
          let open Lib.Location in
          plus_str "ab\ncd" origin = plus_str "cd" (plus_str "ab\n" origin));
    };
    {
      stage = Serializer;
      defect = "float literals serialize to a different or invalid Erlang float";
      holds =
        (fun () ->
          float_round_trips 0.00001 && float_round_trips 12345678901234567.);
    };
    {
      stage = Serializer;
      defect = "backslashes in strings are not escaped";
      holds =
        (fun () ->
          quoted_round_trips '"' "{string,1," (String {|a\|}) {|a\|}
          && quoted_round_trips '"' "{string,1," (String {|t\there|})
               {|t\there|});
    };
    {
      stage = Serializer;
      defect = "backslashes in quoted atoms are not escaped";
      holds =
        (fun () -> quoted_round_trips '\'' "{atom,1," (Atom {|a\b|}) {|a\b|});
    };
    {
      stage = Logger;
      defect = "logging outside Logger.in_file raises Invalid_argument";
      holds =
        (fun () ->
          match Logger.simply_error "outside any file" with
          | () -> true
          | exception Invalid_argument _ -> false);
    };
  ]

let stages = [ Parser; Location; Serializer; Logger ]

let suites =
  stages
  |> List.filter_map (fun stage ->
      match List.filter (fun f -> f.stage = stage) findings with
      | [] -> None
      | fs -> Some ("Defects - " ^ stage_name stage, List.map to_test_case fs))
