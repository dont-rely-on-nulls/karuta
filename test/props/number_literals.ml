module Gen = QCheck2.Gen
module Test = QCheck2.Test
module Expr = Lib.Ast.Expr

let parse literal =
  Lib.Parser.expr
    {
      remaining = BatSubstring.of_string literal;
      loc = Lib.Location.zero_point;
    }

let digits ~max = Gen.(string_size ~gen:numeral (int_range 1 max))
let sign = Gen.oneof_list [ ""; "-" ]

(* 0 is weighted up: its sign is lost if the integer part becomes an int. *)
let whole ~max = Gen.oneof_weighted [ (1, Gen.return "0"); (3, digits ~max) ]

let decimal =
  Gen.(map2 (fun w f -> w ^ "." ^ f) (whole ~max:20) (digits ~max:20))

let classify (sign, unsigned) =
  (if sign = "" then "positive" else "negative")
  ^ if unsigned.[0] = '0' then ", leading zero" else ""

let reads_whole_literal ~name magnitude expected =
  Test.make ~name ~count:1_000 ~collect:classify
    ~print:(fun (sign, unsigned) -> sign ^ unsigned)
    Gen.(pair sign magnitude)
    (fun (sign, unsigned) ->
      let literal = sign ^ unsigned in
      match parse literal with
      | Ok ({ content; loc }, { remaining; _ }) ->
          expected literal content
          && BatSubstring.is_empty remaining
          && loc.startl.offset = 0
          && loc.endl.offset = String.length literal
      | Error _ -> false)

(* Bits, because 0.0 = -0.0. *)
let same_float x y = Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)

let properties =
  [
    reads_whole_literal ~name:"decimals read as the nearest double" decimal
      (fun literal -> function
      | Expr.Float f -> same_float f (float_of_string literal)
      | _ -> false);
    reads_whole_literal ~name:"integers read as their value" (whole ~max:18)
      (fun literal -> function
      | Expr.Integer i -> i = int_of_string literal
      | _ -> false);
  ]
