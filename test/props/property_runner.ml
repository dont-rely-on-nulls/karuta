module Gen = QCheck2.Gen
module Test = QCheck2.Test
module Logger = Lib.Logger
module Parser = Lib.Parser

(* Grammar fragments reach past the first byte; raw bytes keep arbitrary input
   in the domain. Shrinking drops fragments. *)
let fragments =
  [
    "foo";
    "Bar";
    "_";
    "x1";
    "(";
    ")";
    "[";
    "]";
    "{";
    "}";
    "|";
    ",";
    ".";
    "?";
    ":-";
    "#";
    "0";
    "42";
    "-7";
    "3.14";
    "\"s\"";
    "'q'";
    "\"";
    "'";
    "%";
    "% c\n";
    " ";
    "\t";
    "\n";
    "\r\n";
  ]

let source_gen : string Gen.t =
  let open Gen in
  let fragment =
    oneof_weighted [ (9, oneof_list fragments); (1, map (String.make 1) char) ]
  in
  map (String.concat "") (list_size (int_range 0 40) fragment)

type outcome = Accepted | Rejected

(* Syntax errors raise [Exit]; anything else escapes and fails the property. *)
let parse (source : string) : outcome =
  match
    Logger.with_min_level Logger.Level.Unreachable (fun () ->
        Parser.parse "prop.input" source)
  with
  | _ -> Accepted
  | exception Exit -> Rejected

let classify (source : string) : string =
  match parse source with
  | Accepted -> "accepted"
  | Rejected -> "rejected"
  | exception _ -> "crashed"

let parse_returns_or_rejects =
  Test.make ~name:"parse returns or rejects, never crashes" ~count:1_000
    ~print:(Printf.sprintf "%S") ~collect:classify source_gen (fun source ->
      match parse source with Accepted | Rejected -> true)

let to_test_case = QCheck_alcotest.to_alcotest ~speed_level:`Quick

let suite : (string * unit Alcotest.test_case list) list =
  [
    ("Parser - whole file", [ to_test_case parse_returns_or_rejects ]);
    ("Parser - numbers", List.map to_test_case Number_literals.properties);
    Command_line.suite to_test_case;
  ]
  @ List.map
      (fun (name, properties) -> (name, List.map to_test_case properties))
      Arithmetic.suites

let () =
  Eio_main.run @@ fun _ ->
  at_exit Logger.flush;
  Alcotest.run "Karuta properties" suite
