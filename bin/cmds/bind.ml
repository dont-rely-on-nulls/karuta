open Cmdliner

type t = {
  files : string list;
  output_file : string;
  log_level : Lib.Logger.Level.t;
  should_force : bool;
  library_path : string;
}

let should_force_term =
  let info =
    Arg.info [ "f"; "force" ] ~doc:"Force overwriting existing binding files"
      ~docv:"FLAG"
  in
  Arg.value @@ Arg.flag info

let file_terms =
  let info = Arg.info [] ~doc:"Mandatory BEAM files." ~docv:"FILE(.beam)" in
  Arg.non_empty (Arg.pos_all Arg.string [] info)

let output_file_term =
  let message = "Output path for the generated FFI bindings." in
  let default_value = "beam.krt" in
  let info = Arg.info [ "o"; "output" ] ~doc:message in
  Arg.value @@ Arg.opt Arg.string default_value info

let libraby_path_term =
  let message = "Location of the compiled runtime library." in
  let default_value = "runtime" in
  let info = Arg.info [ "l"; "library-path" ] ~doc:message in
  Arg.value @@ Arg.opt Arg.string default_value info

let doc = "Generate FFI bindings for Karuta from compiled BEAM modules"
let man = [ `S Manpage.s_description; `P doc ]

let term combine =
  Term.(
    const combine $ libraby_path_term $ file_terms $ output_file_term
    $ should_force_term $ Log.term)

let cmd combine =
  let info = Cmdliner.Cmd.info "bind" ~doc ~man in
  Cmdliner.Cmd.v info (term combine)
