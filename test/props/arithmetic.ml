(* The integer builtins are relations, so one description of each is enough to
   check every combination of known and unknown arguments. *)

module Gen = QCheck2.Gen
module Test = QCheck2.Test
open Runtime

type relation = {
  name : string;
  holds : int list -> bool;
  valid : int list Gen.t;  (** Arguments for which the relation holds. *)
  determined : int -> int list -> bool;
      (** Whether hiding only the argument at this index leaves one answer. *)
}

let wrong_arity () = invalid_arg "wrong number of arguments"
let small = Gen.int_range (-20) 20

let integer =
  Gen.oneof_weighted
    [ (6, small); (1, Gen.int_range (-1_000_000_000) 1_000_000_000) ]

let always _ _ = true
let never _ _ = false

let ternary name holds valid determined =
  {
    name;
    holds = (function [ a; b; c ] -> holds a b c | _ -> wrong_arity ());
    valid;
    determined;
  }

let binary name holds valid determined =
  {
    name;
    holds = (function [ a; b ] -> holds a b | _ -> wrong_arity ());
    valid;
    determined;
  }

let relations =
  let open Gen in
  [
    ternary "plus"
      (fun a b c -> a + b = c)
      (map2 (fun a b -> [ a; b; a + b ]) integer integer)
      always;
    ternary "minus"
      (fun a b c -> a - b = c)
      (map2 (fun a b -> [ a; b; a - b ]) integer integer)
      always;
    binary "neg" (fun a b -> a = -b) (map (fun a -> [ a; -a ]) integer) always;
    ternary "mult"
      (fun a b c -> a * b = c)
      (map2 (fun a b -> [ a; b; a * b ]) small integer)
      (fun hidden arguments ->
        hidden = 2 || List.nth arguments (1 - hidden) <> 0);
    binary "leq" ( <= ) (map2 (fun a n -> [ a; a + n ]) integer nat_small) never;
    binary "lt" ( < )
      (map2 (fun a n -> [ a; a + n + 1 ]) integer nat_small)
      never;
  ]

type case = { relation : relation; values : int list; hidden : bool list }

let arguments { values; hidden; _ } =
  List.map2
    (fun value hide -> if hide then Unknown else Known value)
    values hidden

(* The full argument list for an answer to [case]. *)
let rec fill arguments answer =
  match (arguments, answer) with
  | [], [] -> []
  | Known n :: rest, _ -> n :: fill rest answer
  | Unknown :: rest, value :: answer -> value :: fill rest answer
  | _ -> invalid_arg "fill"

let show case = show_call case.relation.name (arguments case)

let mode case =
  Printf.sprintf "%-6s %s" case.relation.name
    (String.concat ""
       (List.map (fun hide -> if hide then "?" else "+") case.hidden))

let valid_case relations =
  let open Gen in
  let* relation = oneof_list relations in
  let* values = relation.valid in
  let+ hidden = flatten_list (List.map (fun _ -> bool) values) in
  { relation; values; hidden }

(* Moves one argument, so that most cases no longer hold as written. *)
let any_case relations =
  let open Gen in
  let* case = valid_case relations in
  let* moved = int_bound (List.length case.values - 1) in
  let+ by = oneof_weighted [ (1, return 0); (3, small) ] in
  {
    case with
    values = List.mapi (fun i v -> if i = moved then v + by else v) case.values;
  }

let ask ?milliseconds ~limit case =
  call ?milliseconds ~limit case.relation.name (arguments case)

let property ~count ~name gen check =
  Test.make ~name ~count ~print:show ~collect:mode gen check

let crashed case reason = Test.fail_reportf "%s crashed: %s" (show case) reason

let show_answers answers =
  String.concat "; "
    (List.map (fun a -> String.concat ", " (List.map string_of_int a)) answers)

(* Some searches never end after their last answer, so the properties about
   the answers themselves also accept those found within a short time. *)
let found case =
  match ask ~milliseconds:5 ~limit:4 case with
  | Answers answers | Partial answers -> answers
  | Crashed reason -> crashed case reason

let sound ~count relations =
  property ~count ~name:"answers satisfy the definition" (any_case relations)
    (fun case ->
      List.for_all
        (fun answer ->
          case.relation.holds (fill (arguments case) answer)
          || Test.fail_reportf "wrong answer: %s" (show_answers [ answer ]))
        (found case))

let consistent ~count relations =
  property ~count ~name:"answers hold when put back as arguments"
    (any_case relations) (fun case ->
      List.for_all
        (fun answer ->
          let values = fill (arguments case) answer in
          let hidden = List.map (fun _ -> false) values in
          ask ~limit:2 { case with values; hidden } = Answers [ [] ]
          || Test.fail_reportf "rejected answer: %s" (show_answers [ answer ]))
        (found case))

let distinct ~count relations =
  property ~count ~name:"answers do not repeat" (any_case relations)
    (fun case ->
      let answers = found case in
      List.length (List.sort_uniq compare answers) = List.length answers)

let complete ~count relations =
  property ~count ~name:"a solvable call has an answer" (valid_case relations)
    (fun case ->
      match ask ~limit:1 case with
      | Answers [ _ ] -> true
      | Answers _ -> Test.fail_report "no answers"
      | Partial _ -> Test.fail_report "no answer in time"
      | Crashed reason -> crashed case reason)

let exact ~count relations =
  let one_hidden =
    let open Gen in
    let* case = valid_case relations in
    let+ index = int_bound (List.length case.values - 1) in
    let hide = case.relation.determined index case.values in
    { case with hidden = List.mapi (fun i _ -> hide && i = index) case.values }
  in
  property ~count ~name:"a determined argument has exactly one answer"
    one_hidden (fun case ->
      let expected =
        List.combine case.values case.hidden
        |> List.filter_map (fun (value, hide) ->
            if hide then Some value else None)
      in
      match ask ~limit:2 case with
      | Answers answers ->
          answers = [ expected ]
          || Test.fail_reportf "expected %s, got %s"
               (show_answers [ expected ])
               (show_answers answers)
      | Partial _ -> Test.fail_report "the search did not end"
      | Crashed reason -> crashed case reason)

(* Laws relating several calls *)

let succeeds name values =
  call ~limit:1 name (List.map (fun n -> Known n) values) = Answers [ [] ]

(* The answer to a call whose last arguments are the unknown ones. *)
let result ?(unknown = 1) name values =
  match
    call ~limit:2 name
      (List.map (fun n -> Known n) values @ List.init unknown (fun _ -> Unknown))
  with
  | Answers [ answer ] -> answer
  | _ -> Test.fail_reportf "%s has no single result" name

let law name check =
  Test.make ~name ~count:300
    ~print:QCheck2.Print.(pair int int)
    Gen.(pair integer integer)
    (fun (a, b) -> check a b)

let laws =
  [
    law "plus and mult ignore argument order" (fun a b ->
        result "plus" [ a; b ] = result "plus" [ b; a ]
        && result "mult" [ a; b ] = result "mult" [ b; a ]);
    law "minus undoes plus" (fun a b ->
        result "minus" (result "plus" [ a; b ] @ [ b ]) = [ a ]);
    law "neg twice returns its input" (fun a _ ->
        result "neg" (result "neg" [ a ]) = [ a ]);
    law "lt is leq without equality" (fun a b ->
        succeeds "lt" [ a; b ] = (succeeds "leq" [ a; b ] && a <> b));
  ]

(* Division leaves a remainder of at least 0 and smaller than the divisor.
   Without that range, 11 = 2 * 3 + 5 would also count as a division. *)
let divmod =
  let is_remainder divisor r = 0 <= r && r < abs divisor in
  let valid =
    let open Gen in
    let* magnitude = oneof_weighted [ (1, return 1); (4, int_range 2 20) ] in
    let* divisor = oneof_list [ magnitude; -magnitude ] in
    let* quotient = oneof_weighted [ (1, return 0); (6, integer) ] in
    let+ remainder = int_bound (magnitude - 1) in
    [ (divisor * quotient) + remainder; divisor; quotient; remainder ]
  in
  {
    name = "divmod";
    holds =
      (function
      | [ dividend; divisor; quotient; remainder ] ->
          dividend = (divisor * quotient) + remainder
          && is_remainder divisor remainder
      | _ -> wrong_arity ());
    valid;
    determined = (fun hidden _ -> hidden <> 1);
  }

(* The search must also end, even though quotients never run out. *)
let impossible_remainder =
  let gen =
    let open Gen in
    let* case = valid_case [ divmod ] in
    let* beyond = oneof_weighted [ (1, return 0); (1, nat_small) ] in
    let* below = bool in
    let+ hide_quotient = bool in
    match case.values with
    | [ dividend; divisor; quotient; _ ] ->
        let remainder = if below then -beyond - 1 else abs divisor + beyond in
        {
          case with
          values = [ dividend; divisor; quotient; remainder ];
          hidden = [ true; false; hide_quotient; false ];
        }
    | _ -> wrong_arity ()
  in
  property ~count:300 ~name:"an impossible remainder has no answers" gen
    (fun case ->
      match ask ~milliseconds:500 ~limit:1 case with
      | Answers [] -> true
      | Answers answers | Partial answers ->
          Test.fail_reportf "expected no answers, got %s" (show_answers answers)
      | Crashed reason -> crashed case reason)

let division_law name check =
  law name (fun dividend divisor -> divisor = 0 || check dividend divisor)

let divide dividend divisor =
  match result ~unknown:2 "divmod" [ dividend; divisor ] with
  | [ quotient; remainder ] -> (quotient, remainder)
  | _ -> wrong_arity ()

let divmod_laws =
  [
    impossible_remainder;
    division_law "positive divisors round down, as in Prolog"
      (fun dividend divisor ->
        let divisor = abs divisor in
        let quotient =
          int_of_float (floor (float_of_int dividend /. float_of_int divisor))
        in
        divide dividend divisor = (quotient, dividend - (divisor * quotient)));
    division_law "negating the divisor negates only the quotient"
      (fun dividend divisor ->
        let quotient, remainder = divide dividend divisor in
        divide dividend (-divisor) = (-quotient, remainder));
    division_law "adding the divisor to the dividend adds 1 to the quotient"
      (fun dividend divisor ->
        let quotient, remainder = divide dividend divisor in
        divide (dividend + divisor) divisor = (quotient + 1, remainder));
    division_law "a remainder of 0 means the divisor is a factor"
      (fun quotient divisor ->
        let multiple = quotient * divisor in
        List.for_all
          (fun dividend ->
            succeeds "divmod" [ dividend; divisor; quotient; 0 ]
            = succeeds "mult" [ divisor; quotient; dividend ])
          [ multiple; multiple + 1 ]);
    law "dividing by 0 has no answers" (fun dividend _ ->
        call ~limit:1 "divmod" [ Known dividend; Known 0; Unknown; Unknown ]
        = Answers []);
  ]

let shared ~count relations =
  List.map
    (fun property -> property ~count relations)
    [ sound; consistent; distinct; complete; exact ]

let suites =
  [
    ("Runtime - arithmetic", shared ~count:1_000 relations @ laws);
    ("Runtime - divmod", shared ~count:300 [ divmod ] @ divmod_laws);
  ]
