module Gen = QCheck2.Gen
module Test = QCheck2.Test
module Parser = Lib.Parser

let state_of_source (source : string) : Parser.parser_state =
  { remaining = BatSubstring.of_string source; loc = Lib.Location.zero_point }

let observe (parser : ('a, 'e) Parser.parser) (source : string) :
    (string * int, 'e) result =
  match parser (state_of_source source) with
  | Ok (_, state) ->
      Ok (BatSubstring.to_string state.remaining, state.loc.coordinate.offset)
  | Error _ as error -> error

let byte_string = Gen.string_size_of (Gen.int_range 0 12) Gen.char

let literal_accepts_its_spelling =
  Test.make ~name:"consumes exactly its spelling" ~count:1_000
    ~print:(fun (literal, suffix) ->
      Printf.sprintf "literal=%S suffix=%S" literal suffix)
    Gen.(pair byte_string byte_string)
    (fun (literal, suffix) ->
      match observe (Parser.literal literal) (literal ^ suffix) with
      | Ok (remaining, offset) ->
          remaining = suffix && offset = String.length literal
      | Error _ -> false)

let differs (c : char) (distance : int) : char =
  Char.chr ((Char.code c + 1 + distance) mod 256)

let non_prefix_cases =
  let open Gen in
  let* literal = string_size_of (int_range 1 12) char in
  let* index = int_range 0 (String.length literal - 1) in
  let* distance = int_range 0 254 in
  let+ source = byte_string in
  let source =
    if index < String.length source then
      String.init (String.length source) (fun position ->
          if position = index then differs literal.[index] distance
          else source.[position])
    else source
  in
  (literal, source)

let literal_rejects_other_prefixes =
  Test.make ~name:"rejects any other prefix" ~count:1_000
    ~print:(fun (literal, source) ->
      Printf.sprintf "literal=%S source=%S" literal source)
    non_prefix_cases
    (fun (literal, source) ->
      match Parser.literal literal (state_of_source source) with
      | Error (`WrongPrefix (point, expected)) ->
          point = Lib.Location.zero_point && expected = literal
      | Ok _ | Error _ -> false)

let example_consumes_its_spelling () =
  Alcotest.(check (result (pair string int) string))
    "leaves the suffix and advances by the length of the literal"
    (Ok (" world", 5))
    (Result.map_error
       (fun _ -> "rejected")
       (observe (Parser.literal "hello") "hello world"))

let example_empty_literal_changes_nothing () =
  Alcotest.(check (result (pair string int) string))
    "empty literal keeps the input and the offset"
    (Ok ("x", 0))
    (Result.map_error (fun _ -> "rejected") (observe (Parser.literal "") "x"))

let example_multiline_literal_advances_by_bytes () =
  Alcotest.(check (result (pair string int) string))
    "a newline inside the literal counts as one byte"
    (Ok ("c", 3))
    (Result.map_error
       (fun _ -> "rejected")
       (observe (Parser.literal "a\nb") "a\nbc"))

let example_rejects_other_prefix () =
  match Parser.literal "ab" (state_of_source "aXb") with
  | Error (`WrongPrefix (point, expected)) ->
      Alcotest.(check string) "reports the expected literal" "ab" expected;
      Alcotest.(check int) "reports the start offset" 0 point.coordinate.offset
  | Ok _ | Error _ -> Alcotest.fail "literal should have rejected the input"

let to_test_case = QCheck_alcotest.to_alcotest ~speed_level:`Quick

let suite : (string * unit Alcotest.test_case list) list =
  [
    ( "Parser - literal",
      List.map to_test_case
        [ literal_accepts_its_spelling; literal_rejects_other_prefixes ]
      @ [
          Alcotest.test_case "example: consumes its spelling" `Quick
            example_consumes_its_spelling;
          Alcotest.test_case "example: empty literal changes nothing" `Quick
            example_empty_literal_changes_nothing;
          Alcotest.test_case "example: multiline literal advances by bytes"
            `Quick example_multiline_literal_advances_by_bytes;
          Alcotest.test_case "example: rejects another prefix" `Quick
            example_rejects_other_prefix;
        ] );
  ]

let () =
  Eio_main.run @@ fun _ ->
  at_exit Lib.Logger.flush;
  Alcotest.run "Karuta properties" suite
