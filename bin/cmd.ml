open Cmdliner

type cmd = Compile of Cmds.Compile.t | Bind of Cmds.Bind.t

let compile runner =
  let combine files artifact output_path log_level =
    Compile { files; artifact; output_path; log_level } |> runner
  in
  Cmds.Compile.cmd combine

let bind runner =
  let combine library_path files output_file should_force log_level =
    Bind { files; output_file; log_level; should_force; library_path } |> runner
  in
  Cmds.Bind.cmd combine

let root_doc = "Welcome to Karuta!"

let root_man =
  [
    `S Manpage.s_description;
    `P "A relational programming language for both applications and databases!";
  ]

let root_term = Term.ret (Term.const (`Help (`Pager, None)))
let root_info = Cmd.info "karuta" ~doc:root_doc ~man:root_man

let help =
  let info = Cmd.info "help" in
  Cmd.v info root_term

let subcommands runner = [ compile runner; bind runner; help ]

let parse_command_line_and_run (runner : cmd -> unit) =
  runner |> subcommands |> Cmd.group root_info ~default:root_term |> Cmd.eval
