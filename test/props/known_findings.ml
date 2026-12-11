(* Confirmed defects, grouped by the compiler stage that owns them. [holds]
   states the correct behaviour: the case passes while the defect reproduces
   and fails once fixed, so the suite stays green without hiding the defect. *)

type stage = Parser | Location | Serializer

let stage_name = function
  | Parser -> "parser"
  | Location -> "location"
  | Serializer -> "serializer"

type finding = { stage : stage; defect : string; holds : unit -> bool }

let to_test_case { defect; holds; _ } =
  Alcotest.test_case defect `Quick @@ fun () ->
  if holds () then
    Alcotest.failf "No longer reproduces: make it a regular regression test."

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
  ]

let stages = [ Parser; Location; Serializer ]

let suites =
  stages
  |> List.filter_map (fun stage ->
      match List.filter (fun f -> f.stage = stage) findings with
      | [] -> None
      | fs ->
          Some ("Known defects - " ^ stage_name stage, List.map to_test_case fs))
