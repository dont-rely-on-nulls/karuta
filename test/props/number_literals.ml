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

(* Odd integers above 2^53 lie halfway between two doubles. *)
let halfway =
  Gen.(
    map (fun k -> string_of_int ((1 lsl 53) + (2 * k) + 1)) (int_bound 9_999))

(* Enough leading zeros reach subnormals and underflow to zero. *)
let small_fraction =
  Gen.(
    map2 (fun n d -> String.make n '0' ^ d) (int_range 300 330) (digits ~max:5))

let decimal =
  let open Gen in
  let join w f = w ^ "." ^ f in
  oneof_weighted
    [
      (6, map2 join (whole ~max:20) (digits ~max:20));
      (1, map2 join halfway (oneof_list [ "0"; "00001" ]));
      (1, map (join "0") small_fraction);
      (1, return "0.0");
    ]

let classify (sign, unsigned) =
  let value = float_of_string unsigned in
  (if sign = "" then "positive " else "negative ")
  ^
  match classify_float value with
  | FP_zero -> "zero"
  | FP_subnormal -> "subnormal"
  | _ when value < 1. -> "below 1"
  | _ -> "1 or more"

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

let exact_of_literal literal =
  match String.split_on_char '.' literal with
  | [ whole; fraction ] ->
      Num.(
        num_of_string (whole ^ fraction)
        // (Int 10 **/ Int (String.length fraction)))
  | _ -> invalid_arg "exact_of_literal"

let exact_of_float f =
  let mantissa, exponent = Float.frexp f in
  Num.(
    num_of_string (Printf.sprintf "%.0f" (Float.ldexp mantissa 53))
    */ (Int 2 **/ Int (exponent - 53)))

(* Exact arithmetic, so the check does not rely on float_of_string: no
   neighbour is closer, ties go to the even one, and the sign is kept. *)
let is_nearest literal f =
  let exact = exact_of_literal literal in
  let distance f = Num.(abs_num (exact -/ exact_of_float f)) in
  let even = Int64.(equal (logand (bits_of_float f) 1L) 0L) in
  Float.is_finite f
  && Float.sign_bit f = (literal.[0] = '-')
  && List.for_all
       (fun neighbour ->
         match Num.compare_num (distance f) (distance neighbour) with
         | 0 -> even
         | order -> order < 0)
       [ Float.pred f; Float.succ f ]

let properties =
  [
    reads_whole_literal ~name:"decimals read as the nearest double" decimal
      (fun literal -> function
      | Expr.Float f -> is_nearest literal f
      | _ -> false);
    reads_whole_literal ~name:"integers read as their value" (whole ~max:18)
      (fun literal -> function
      | Expr.Integer i -> Num.(Int i =/ num_of_string literal)
      | _ -> false);
  ]
