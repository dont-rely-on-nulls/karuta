open Lib
open Lib.Parser
open Lib.Location
open Alcotest

let parse_expr source =
  expr { remaining = BatSubstring.of_string source; loc = zero_point }

let reads literal expected () =
  match parse_expr (literal ^ " rest") with
  | Error _ -> fail "expr should parse a number"
  | Ok ({ content; loc }, { remaining; _ }) ->
      check bool "captures the value" true (content = expected);
      check string "leaves remaining input" " rest"
        (BatSubstring.to_string remaining);
      check int "starts at the sign or first digit" 0 loc.startl.offset;
      check int "ends after the last digit" (String.length literal)
        loc.endl.offset

let fails_without_fraction () =
  match parse_expr "1.x" with
  | Ok _ -> fail "expr should reject a decimal without fraction digits"
  | Error (`NotADigit { coordinate; _ }) ->
      check int "reports the position after the dot" 2 coordinate.offset
  | Error _ -> fail "expr returned an unexpected error"

(* The largest double is about 1.8e308. *)
let largest = "17" ^ String.make 307 '0' ^ ".0"
let too_large = "18" ^ String.make 307 '0' ^ ".0"

let fails_out_of_range literal () =
  match parse_expr literal with
  | Ok _ -> fail "expr should reject a decimal beyond the float range"
  | Error (`FloatOutOfRange { startl; endl; _ }) ->
      check int "starts at the sign or first digit" 0 startl.offset;
      check int "ends after the last digit" (String.length literal) endl.offset
  | Error _ -> fail "expr returned an unexpected error"

let tests =
  List.map
    (fun (literal, expected) ->
      test_case ("reads " ^ literal) `Quick (reads literal expected))
    [
      ("3.0", Ast.Expr.float 3.0);
      ("-1.5", Ast.Expr.float (-1.5));
      ("-0.25", Ast.Expr.float (-0.25));
      ("1.87", Ast.Expr.float 1.87);
      ("1.38664", Ast.Expr.float 1.38664);
      ("-7", Ast.Expr.integer (-7));
    ]
  @ [
      test_case "fails without fraction digits" `Quick fails_without_fraction;
      test_case "reads close to the float limit" `Quick
        (reads largest (Ast.Expr.float 1.7e308));
      test_case "fails above the float range" `Quick
        (fails_out_of_range too_large);
      test_case "fails below the float range" `Quick
        (fails_out_of_range ("-" ^ too_large));
    ]
