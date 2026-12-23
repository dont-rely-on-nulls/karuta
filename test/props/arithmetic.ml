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

let property ?(count = 1_000) ~name gen check =
  Test.make ~name ~count ~print:show ~collect:mode gen check

let crashed case reason = Test.fail_reportf "%s crashed: %s" (show case) reason

let show_answers answers =
  String.concat "; "
    (List.map (fun a -> String.concat ", " (List.map string_of_int a)) answers)

(* Some searches never end after their last answer, so the properties about
   the answers themselves also accept those found within a short time. *)
let found case =
  match ask ~milliseconds:50 ~limit:4 case with
  | Answers answers | Partial answers -> answers
  | Crashed reason -> crashed case reason

let sound relations =
  property ~name:"answers satisfy the definition" (any_case relations)
    (fun case ->
      List.for_all
        (fun answer ->
          case.relation.holds (fill (arguments case) answer)
          || Test.fail_reportf "wrong answer: %s" (show_answers [ answer ]))
        (found case))

let consistent relations =
  property ~name:"answers hold when put back as arguments" (any_case relations)
    (fun case ->
      List.for_all
        (fun answer ->
          let values = fill (arguments case) answer in
          let hidden = List.map (fun _ -> false) values in
          ask ~limit:2 { case with values; hidden } = Answers [ [] ]
          || Test.fail_reportf "rejected answer: %s" (show_answers [ answer ]))
        (found case))

let distinct relations =
  property ~name:"answers do not repeat" (any_case relations) (fun case ->
      let answers = found case in
      List.length (List.sort_uniq compare answers) = List.length answers)

let complete relations =
  property ~name:"a solvable call has an answer" (valid_case relations)
    (fun case ->
      match ask ~limit:1 case with
      | Answers [ _ ] -> true
      | Answers _ -> Test.fail_report "no answers"
      | Partial _ -> Test.fail_report "no answer in time"
      | Crashed reason -> crashed case reason)

let exact relations =
  let one_hidden =
    let open Gen in
    let* case = valid_case relations in
    let+ index = int_bound (List.length case.values - 1) in
    let hide = case.relation.determined index case.values in
    { case with hidden = List.mapi (fun i _ -> hide && i = index) case.values }
  in
  property ~name:"a determined argument has exactly one answer" one_hidden
    (fun case ->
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

let properties =
  List.map
    (fun property -> property relations)
    [ sound; consistent; distinct; complete; exact ]
  @ laws
