(* Runs the real executable: a mistake by the user must end in an error message
   and a normal exit code, never in an internal error. *)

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
    [ karuta; "compile"; "-p"; in_directory path ]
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

let suite =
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
      Alcotest.test_case "debug without a position" `Quick
        debug_without_position;
    ] )
