(* Compiles and runs a Karuta program with the real executable. A subprocess
   is needed because the compiler exits the process on errors. *)

type outcome =
  | Answers of string list
  | Rejected of string
  | Crashed of string
  | Timed_out

let show = function
  | Answers [] -> "no answers"
  | Answers answers -> String.concat "; " answers
  | Rejected message -> "rejected: " ^ message
  | Crashed message -> "crashed: " ^ message
  | Timed_out -> "no answer within 10s"

let build_root =
  Filename.(dirname (dirname (dirname (Unix.realpath Sys.executable_name))))

let write path text =
  Out_channel.with_open_bin path (fun oc -> output_string oc text)

let read path = In_channel.with_open_bin path In_channel.input_all
let without_colors = Str.global_replace (Str.regexp "\027\\[[0-9;]*m") ""

let contains text part =
  match Str.search_forward (Str.regexp_string part) text 0 with
  | _ -> true
  | exception Not_found -> false

let lines text =
  String.split_on_char '\n' text
  |> List.map String.trim
  |> List.filter (( <> ) "")

let summary text =
  String.concat " " (List.filteri (fun i _ -> i < 3) (lines text))

(* The heap cap keeps runaway recursion from exhausting memory. *)
let execute directory command =
  let log = Filename.concat directory "log" in
  let status =
    Sys.command
      (Printf.sprintf
         "cd %s && ERL_FLAGS='+hmax 30000000 +hmaxk true' timeout 10 %s > %s \
          2>&1"
         (Filename.quote directory) command (Filename.quote log))
  in
  (status, without_colors (read log))

let answers output =
  match Str.split_delim (Str.regexp_string "---------\n") output with
  | [] -> []
  | _before_first :: answers ->
      List.map (fun answer -> String.concat ", " (lines answer)) answers

(* The first [limit] answers of [source], compiled as module [root]. *)
let run ?(root = "main") ?(limit = 3) source =
  let directory = Filename.temp_dir "karuta" "" in
  let file name = Filename.concat directory name in
  Fun.protect ~finally:(fun () ->
      Array.iter (fun name -> Sys.remove (file name)) (Sys.readdir directory);
      Sys.rmdir directory)
  @@ fun () ->
  write (file (root ^ ".krt")) source;
  List.iter
    (fun beam ->
      write (file beam)
        (read (String.concat "/" [ build_root; "runtime"; beam ])))
    [ "karuta.beam"; "kanren.beam" ];
  let compile =
    Filename.quote_command
      (String.concat "/" [ build_root; "bin"; "main.exe" ])
      [ "compile"; "-p"; "."; "-o"; "play"; "-r"; root; root ^ ".krt" ]
  in
  match execute directory compile with
  | 124, _ -> Timed_out
  | 0, _ -> (
      match execute directory (Printf.sprintf "./play %d" limit) with
      | 0, output -> Answers (answers output)
      | 124, _ -> Timed_out
      | _, output -> Crashed (summary output))
  | _, output
    when contains output "[ERROR]" && not (contains output "uncaught exception")
    ->
      Rejected (summary output)
  | _, output -> Crashed (summary output)
