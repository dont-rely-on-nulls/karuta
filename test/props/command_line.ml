(* Runs the real executable: a mistake by the user must end in an error message
   and a normal exit code, never in an internal error. *)

module Gen = QCheck2.Gen
module Test = QCheck2.Test

type source =
  | Valid
  | Syntax_error
  | No_query
  | Empty
  | Wrong_extension
  | Missing

type erlc = Real | Fake of int  (** Stands in for [erlc], exiting as told. *)

let show_source = function
  | Valid -> "valid"
  | Syntax_error -> "syntax error"
  | No_query -> "no query"
  | Empty -> "empty"
  | Wrong_extension -> "wrong extension"
  | Missing -> "missing"

let contents = function
  | Valid | Wrong_extension -> Some "p[1]. p[X]?\n"
  | Syntax_error -> Some "p[.\n"
  | No_query -> Some "p[1].\n"
  | Empty -> Some ""
  | Missing -> None

type run = {
  directory : string;
  code : int;
  output : string;  (** Both streams, without colors. *)
  play : bool;  (** Whether the executable was written. *)
}

let karuta =
  Filename.concat (Filename.dirname Sys.executable_name) "../../bin/main.exe"

let write path text =
  Out_channel.with_open_bin path (fun oc -> output_string oc text)

let with_directory f =
  let directory = Filename.temp_dir "karuta" "" in
  Fun.protect
    ~finally:(fun () ->
      Array.iter
        (fun name -> Sys.remove (Filename.concat directory name))
        (Sys.readdir directory);
      Sys.rmdir directory)
    (fun () -> f directory)

let environment directory = function
  | Real -> Unix.environment ()
  | Fake code ->
      let erlc = Filename.concat directory "erlc" in
      write erlc (Printf.sprintf "#!/bin/sh\nexit %d\n" code);
      Unix.chmod erlc 0o755;
      let is_path = String.starts_with ~prefix:"PATH=" in
      Unix.environment () |> Array.to_list
      |> List.filter (Fun.negate is_path)
      |> List.cons ("PATH=" ^ directory ^ ":" ^ Sys.getenv "PATH")
      |> Array.of_list

let file_name (name, source) =
  name ^ if source = Wrong_extension then ".txt" else ".krt"

(* [path] is relative to the directory of the sources. *)
let compile ?(erlc = Fake 0) ?(path = ".") ?(options = []) ?root files =
  with_directory @@ fun directory ->
  let in_directory = Filename.concat directory in
  List.iter
    (fun ((_, source) as file) ->
      Option.iter (write (in_directory (file_name file))) (contents source))
    files;
  let arguments =
    [ karuta; "compile"; "-p"; in_directory path; "-o"; in_directory "play" ]
    @ options
    @ Option.fold ~none:[] ~some:(fun name -> [ "-r"; name ]) root
    @ List.map (fun file -> in_directory (file_name file)) files
  in
  let log = in_directory "log" in
  let out = Unix.openfile log [ O_CREAT; O_WRONLY; O_APPEND ] 0o600 in
  let pid =
    Unix.create_process_env karuta (Array.of_list arguments)
      (environment directory erlc)
      Unix.stdin out out
  in
  Unix.close out;
  let code =
    match Unix.waitpid [] pid with
    | _, WEXITED code -> code
    | _, (WSIGNALED signal | WSTOPPED signal) -> -signal
  in
  let colors = Str.regexp "\027\\[[0-9]+m" in
  {
    directory;
    code;
    output =
      In_channel.with_open_bin log In_channel.input_all
      |> Str.global_replace colors "";
    play = Sys.file_exists (in_directory "play");
  }

let contains text part =
  match Str.search_forward (Str.regexp_string part) text 0 with
  | _ -> true
  | exception Not_found -> false

type case = { files : (string * source) list; root : string; erlc : int }
type expectation = Succeeds | Fails | Unspecified

(* A broken file that the root doesn't import is unspecified: today it is
   ignored without an error. *)
let expectation { files; root; erlc } =
  let has source = List.exists (fun (_, s) -> s = source) files in
  if has Missing || has Wrong_extension then Fails
  else
    match List.assoc_opt root files with
    | Some Valid when erlc <> 0 -> Fails
    | Some Valid when List.for_all (fun (_, s) -> s = Valid) files -> Succeeds
    | Some Valid -> Unspecified
    | _ -> Fails

let case_gen =
  let open Gen in
  let source =
    oneof_weighted
      [
        (8, return Valid);
        (2, return Syntax_error);
        (2, return No_query);
        (2, return Empty);
        (1, return Wrong_extension);
        (1, return Missing);
      ]
  in
  let files =
    map
      (List.mapi (fun i source -> (Printf.sprintf "m%d" i, source)))
      (list_size (int_range 1 3) source)
  in
  let root = oneof_weighted [ (6, return "m0"); (1, return "main") ] in
  let erlc = oneof_weighted [ (3, return 0); (1, int_range 1 3) ] in
  map3 (fun files root erlc -> { files; root; erlc }) files root erlc

let show_case { files; root; erlc } =
  let file ((_, source) as f) = file_name f ^ " (" ^ show_source source ^ ")" in
  Printf.sprintf "%s, root %s, erlc exits with %d"
    (String.concat ", " (List.map file files))
    root erlc

let reports_mistakes =
  Test.make ~name:"mistakes are reported, never internal errors" ~count:150
    ~print:show_case
    ~collect:(fun case ->
      match expectation case with
      | Succeeds -> "succeeds"
      | Fails -> "fails"
      | Unspecified -> "unspecified")
    case_gen
    (fun ({ files; root; erlc } as case) ->
      let { code; output; _ } = compile ~erlc:(Fake erlc) ~root files in
      let reported =
        match code with
        | 0 -> true
        | 1 -> contains output "[ERROR]"
        | 124 -> contains output "Usage: karuta"
        | _ -> false
      in
      let expected =
        match expectation case with
        | Succeeds -> code = 0
        | Fails -> code <> 0
        | Unspecified -> true
      in
      (reported && expected && not (contains output "internal error"))
      || Test.fail_reportf "exit %d, output:\n%s" code output)

let check_run ~code ~messages run =
  List.iter
    (fun message ->
      if not (contains run.output message) then
        Alcotest.failf "expected: %s\nreceived: %s" message run.output)
    messages;
  Alcotest.(check int) "exit code" code run.code

let fails ?erlc ?path ?options ?root ~code ~messages name files =
  Alcotest.test_case name `Quick @@ fun () ->
  check_run ~code ~messages (compile ?erlc ?path ?options ?root files)

let compiles_with_erlc () =
  let run = compile ~erlc:Real ~root:"m0" [ ("m0", Valid) ] in
  check_run ~code:0 ~messages:[] run;
  Alcotest.(check bool) "wrote the executable" true run.play

let debug_without_position () = Lib.Logger.debug "no position"

let suite to_test_case =
  ( "Command line",
    [
      Alcotest.test_case "valid program" `Quick compiles_with_erlc;
      fails "default root not found" ~code:1
        ~messages:[ "[ERROR] Root module 'main' could not be found" ]
        [ ("m0", Valid) ];
      fails "root without a query" ~root:"m0" ~code:1
        ~messages:[ "[ERROR]"; "Module does not have a query" ]
        [ ("m0", No_query) ];
      fails "wrong extension" ~root:"m0" ~code:1
        ~messages:[ "[ERROR]"; "m0.txt' has invalid extension"; "'.krt'" ]
        [ ("m0", Wrong_extension) ];
      fails "erlc failure, next to messages about a file" ~root:"m0"
        ~erlc:(Fake 3) ~options:[ "--log-level"; "debug" ] ~code:1
        ~messages:[ "Exited with status code: 3"; "Persisting m0" ]
        [ ("m0", Valid) ];
      fails "missing file" ~root:"m0" ~code:124 ~messages:[ "m0.krt" ]
        [ ("m0", Missing) ];
      fails "missing output folder" ~root:"m0" ~path:"nowhere" ~code:124
        ~messages:[ "nowhere" ]
        [ ("m0", Valid) ];
      Alcotest.test_case "debug without a position" `Quick
        debug_without_position;
      to_test_case reports_mistakes;
    ] )
