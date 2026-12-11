(* Confirmed defects, grouped by the compiler stage that owns them. [holds]
   states the correct behaviour: the case passes while the defect reproduces
   and fails once fixed, so the suite stays green without hiding the defect. *)

type stage = Parser

let stage_name = function Parser -> "parser"

type finding = { stage : stage; defect : string; holds : unit -> bool }

let to_test_case { defect; holds; _ } =
  Alcotest.test_case defect `Quick @@ fun () ->
  if holds () then
    Alcotest.failf "No longer reproduces: make it a regular regression test."

let findings : finding list = []
let stages = [ Parser ]

let suites =
  stages
  |> List.filter_map (fun stage ->
      match List.filter (fun f -> f.stage = stage) findings with
      | [] -> None
      | fs ->
          Some ("Known defects - " ^ stage_name stage, List.map to_test_case fs))
