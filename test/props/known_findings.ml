(* Confirmed defects, grouped by the compiler stage that owns them. Each case
   reports every failing input with its expected and received values. *)

type stage =
  | Parser
  | Location
  | Preprocessor
  | Code_generator
  | Serializer
  | Executable
  | Runtime
  | Logger
  | Finger_tree

let stage_name = function
  | Parser -> "parser"
  | Location -> "location"
  | Preprocessor -> "preprocessor"
  | Code_generator -> "code generator"
  | Serializer -> "serializer"
  | Executable -> "executable"
  | Runtime -> "runtime"
  | Logger -> "logger"
  | Finger_tree -> "finger tree"

type example = {
  input : string;
  expected : string;
  received : string;
  ok : bool;
}

type finding = {
  stage : stage;
  defect : string;
  examples : unit -> example list;
}

let show { input; expected; received; _ } =
  Printf.sprintf "  input:    %s\n  expected: %s\n  received: %s" input expected
    received

(* Backtraces are recorded only while examples run, so a crash can be located
   without Alcotest appending a trace of its own frames to the report. *)
let with_backtraces f =
  let recording = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  Fun.protect ~finally:(fun () -> Printexc.record_backtrace recording) f

let to_test_case { defect; examples; _ } =
  Alcotest.test_case defect `Quick @@ fun () ->
  match List.filter (fun e -> not e.ok) (with_backtraces examples) with
  | [] -> ()
  | failed ->
      failwith
        (Printf.sprintf "%s\n%s" defect
           (String.concat "\n\n" (List.map show failed)))

(* "raised <exn> at <file>:<line>", from the innermost frame in the compiler. *)
let describe_crash e =
  let backtrace = Printexc.get_backtrace () in
  let frame = Str.regexp {|file "\(lib/[^"]*\)", line \([0-9]+\)|} in
  let at =
    match Str.search_forward frame backtrace 0 with
    | _ ->
        Printf.sprintf " at %s:%s"
          (Str.matched_group 1 backtrace)
          (Str.matched_group 2 backtrace)
    | exception Not_found -> ""
  in
  "raised " ^ Printexc.to_string e ^ at

module Logger = Lib.Logger

let parse source =
  Logger.in_file "defect.krt" @@ fun () ->
  Logger.with_min_level Logger.Level.Unreachable @@ fun () ->
  Lib.Parser.parse "defect.krt" source

(* Syntax errors must raise [Exit]; any other exception is a crash. *)
let parses_or_rejects source =
  let received, ok =
    match parse source with
    | _ -> ("parsed", true)
    | exception Exit -> ("syntax error", true)
    | exception e -> (describe_crash e, false)
  in
  { input = source; expected = "parsed, or a syntax error"; received; ok }

let show_float = Printf.sprintf "%.17g"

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
  let expected = float_of_string literal in
  let parsed = parsed_float literal in
  {
    input = literal;
    expected = show_float expected;
    received = Option.fold ~none:"no float parsed" ~some:show_float parsed;
    ok = parsed = Some expected;
  }

let show_coordinate ({ offset; line_offset; line } : Lib.Location.coordinate) =
  Printf.sprintf "line %d, column %d (offset %d)" line (offset - line_offset)
    offset

let serialize literal = Lib.Beam.Serializer.Expression.string_of_literal literal

(* Erlang float syntax requires a dot before any exponent. *)
let erlang_float = Str.regexp {|^-?[0-9]+\.[0-9]+\([eE][-+]?[0-9]+\)?$|}

let float_round_trips literal =
  let f = float_of_string literal in
  let text = serialize (Float f) in
  let payload = String.sub text 9 (String.length text - 10) in
  let received, ok =
    if not (Str.string_match erlang_float payload 0) then
      (text ^ ", not an Erlang float", false)
    else
      let value = float_of_string payload in
      (Printf.sprintf "%s, which reads as %s" text (show_float value), value = f)
  in
  {
    input = literal;
    expected = "an Erlang float equal to " ^ show_float f;
    received;
    ok;
  }

(* Erlang needs [\] and the delimiter escaped inside a quoted literal. *)
let escaped quote value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if c = '\\' || c = quote then Buffer.add_char buf '\\';
      Buffer.add_char buf c)
    value;
  Buffer.contents buf

let quoted_round_trips quote tag literal value =
  let q = String.make 1 quote in
  let expected = Printf.sprintf "{%s,1,%s%s%s}" tag q (escaped quote value) q in
  let received = serialize literal in
  { input = value; expected; received; ok = expected = received }

let parses source =
  let received, ok =
    match parse source with
    | _ -> ("parsed", true)
    | exception Exit -> ("syntax error", false)
    | exception e -> (describe_crash e, false)
  in
  { input = source; expected = "parsed"; received; ok }

let runs ?root ?limit ~expected ~ok source =
  let outcome = Program.run ?root ?limit source in
  let input =
    match root with
    | None -> source
    | Some name -> Printf.sprintf "%s (in %s.krt)" source name
  in
  { input; expected; received = Program.show outcome; ok = ok outcome }

let answers ?limit expected =
  runs ?limit
    ~expected:(Program.show (Answers expected))
    ~ok:(( = ) (Program.Answers expected))

(* The program [main[X] :- <goals>. main[X]?] *)
let query goals = Printf.sprintf "main[X] :- %s. main[X]?" goals

let findings : finding list =
  [
    {
      stage = Parser;
      defect = "integer literal wider than max_int crashes";
      examples = (fun () -> [ parses_or_rejects "p[99999999999999999999]." ]);
    };
    {
      stage = Parser;
      defect = "negative decimal adds its fraction instead of subtracting";
      examples = (fun () -> [ reads_as_ocaml "-1.5"; reads_as_ocaml "-0.25" ]);
    };
    {
      stage = Parser;
      defect = "decimals are rounded differently from float_of_string";
      examples = (fun () -> [ reads_as_ocaml "1.87"; reads_as_ocaml "1.38664" ]);
    };
    {
      stage = Location;
      defect = "plus_str miscounts the column after a multi-line string";
      examples =
        (fun () ->
          let open Lib.Location in
          let expected = plus_str "cd" (plus_str "ab\n" origin) in
          let received = plus_str "ab\ncd" origin in
          [
            {
              input = {|plus_str "ab\ncd" origin|};
              expected = show_coordinate expected;
              received = show_coordinate received;
              ok = expected = received;
            };
          ]);
    };
    {
      stage = Serializer;
      defect = "float literals serialize to a different or invalid Erlang float";
      examples =
        (fun () ->
          [
            float_round_trips "0.00001"; float_round_trips "12345678901234567.0";
          ]);
    };
    {
      stage = Serializer;
      defect = "backslashes in strings are not escaped";
      examples =
        (fun () ->
          [
            quoted_round_trips '"' "string" (String {|a\|}) {|a\|};
            quoted_round_trips '"' "string" (String {|t\there|}) {|t\there|};
          ]);
    };
    {
      stage = Serializer;
      defect = "backslashes in quoted atoms are not escaped";
      examples =
        (fun () -> [ quoted_round_trips '\'' "atom" (Atom {|a\b|}) {|a\b|} ]);
    };
    {
      stage = Logger;
      defect = "logging outside Logger.in_file raises Invalid_argument";
      examples =
        (fun () ->
          let received, ok =
            match Logger.simply_error "outside any file" with
            | () -> ("message logged", true)
            | exception e -> (describe_crash e, false)
          in
          [
            {
              input = {|Logger.simply_error "outside any file"|};
              expected = "message logged";
              received;
              ok;
            };
          ]);
    };
    {
      stage = Parser;
      defect = "a nullary head directly followed by :- is a syntax error";
      examples = (fun () -> [ parses "foo:-bar." ]);
    };
    {
      stage = Parser;
      defect = "a directive without a body rejects a space before its period";
      examples = (fun () -> [ parses ":- import[m] ." ]);
    };
    {
      stage = Preprocessor;
      defect = "karuta:comment is not removed from queries";
      examples =
        (fun () -> [ answers [ "X = 1" ] "p[1]. p[X], karuta:comment[note]?" ]);
    };
    {
      stage = Code_generator;
      defect = "recursion through a clause without variables never answers";
      examples =
        (fun () -> [ answers ~limit:1 [ "X = a" ] "p[a]. p[b] :- p[b]. p[X]?" ]);
    };
    {
      stage = Code_generator;
      defect = "predicates named after an old Erlang BIF do not compile";
      examples =
        (fun () ->
          [
            answers [ "X = 1" ] "size[1]. main[X] :- size[X]. main[X]?";
            answers [ "X = 1" ]
              "element[1, a]. main[X] :- element[X, a]. main[X]?";
          ]);
    };
    {
      stage = Executable;
      defect = "root module names are not quoted in the play script";
      examples =
        (fun () ->
          List.map
            (fun root ->
              runs ~root ~expected:"X = 1"
                ~ok:(( = ) (Program.Answers [ "X = 1" ]))
                "p[1]. p[X]?")
            [ "2024"; "my module" ]);
    };
    {
      stage = Executable;
      defect = "modules can take the name of an Erlang or runtime module";
      examples =
        (fun () ->
          List.map
            (fun root ->
              runs ~root ~expected:"X = 1, or a compile error"
                ~ok:(function
                  | Program.Answers [ "X = 1" ] | Rejected _ -> true
                  | _ -> false)
                "p[1]. p[X]?")
            [ "lists"; "kanren" ]);
    };
    {
      stage = Runtime;
      defect = "karuta:dee and karuta:dum compile but are undefined";
      examples =
        (fun () ->
          [
            answers [ "X = 1" ] (query "karuta:dee, karuta:eq[X, 1]");
            answers [] (query "karuta:dum, karuta:eq[X, 1]");
          ]);
    };
    {
      stage = Runtime;
      defect = "divmod finds dividends for impossible remainders";
      examples =
        (fun () ->
          [
            answers [] (query "karuta:divmod[X, 2, 3, 5]");
            answers [] (query "karuta:divmod[X, 2, 3, -1]");
          ]);
    };
    {
      stage = Runtime;
      defect = "mult crashes when solving for a factor of a float";
      examples =
        (fun () ->
          [
            runs ~expected:"X = 1.5, or no answers"
              ~ok:(function Program.Answers _ -> true | _ -> false)
              (query "karuta:mult[X, 2, 3.0]");
          ]);
    };
    {
      stage = Runtime;
      defect = "arithmetic rejects its own answers when floats meet integers";
      examples =
        (fun () ->
          [
            answers [ "X = 1" ] (query "karuta:neg[-1.5, 1.5], karuta:eq[X, 1]");
            answers
              [ "X = 1.50000000000000000000e+00" ]
              (query "karuta:plus[X, 1.5, 3], karuta:plus[X, 1.5, 3]");
          ]);
    };
    {
      stage = Runtime;
      defect = "printing a list with an unbound or non-list tail crashes";
      examples =
        (fun () ->
          List.map
            (fun goals ->
              runs ~expected:"one answer for X"
                ~ok:(function Program.Answers [ _ ] -> true | _ -> false)
                (query goals))
            [ "karuta:eq[X, [1 | T]]"; "karuta:eq[X, [1 | 2]]" ]);
    };
    {
      stage = Finger_tree;
      defect = "FT.sort duplicates some elements and drops others";
      examples =
        (fun () ->
          let show l =
            "[" ^ String.concat "; " (List.map string_of_int l) ^ "]"
          in
          let input = [ 2; 1 ] in
          let expected = List.sort Int.compare input in
          let received = Lib.FT.(to_list (sort Int.compare (of_list input))) in
          [
            {
              input = "FT.sort " ^ show input;
              expected = show expected;
              received = show received;
              ok = expected = received;
            };
          ]);
    };
  ]

let stages =
  [
    Parser;
    Location;
    Preprocessor;
    Code_generator;
    Serializer;
    Executable;
    Runtime;
    Logger;
    Finger_tree;
  ]

let suites =
  stages
  |> List.filter_map (fun stage ->
      match List.filter (fun f -> f.stage = stage) findings with
      | [] -> None
      | fs -> Some ("Defects - " ^ stage_name stage, List.map to_test_case fs))
