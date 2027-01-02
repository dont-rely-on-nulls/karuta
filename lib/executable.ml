open Shared.Compiler

type runner = query:string -> consume:string -> string

let run_lazy ~config ~query ~consume =
  Printf.sprintf "(funcall %s (kanren:run-lazy %s %s))" consume config query

let default_runner = run_lazy ~config:"(map)"

type payload = {
  persist : Persist.raw;
  run : runner;
  filename : string;
  root_module : string;
  imports : string FT.t;
}

let emit { persist; run; filename; root_module; imports } =
  let shebang = "#!/usr/bin/env lfescript\n\n" in
  let query =
    Printf.sprintf "(funcall (mref (call '%s '||) 'query))" root_module
  in
  let add_paths =
    "  (code:add_paths (list"
    ^ FT.fold_left
        (fun acc path -> acc ^ " " ^ Beam.Serializer.escape_string path)
        "" imports
    ^ "))\n"
  in
  let body =
    Printf.sprintf
      "  (let ((take-fn\n\
      \          (case args\n\
      \            ((list) (fun kanren:take-all 1))\n\
      \            ((list \"inf\") (fun kanren:take-all 1))\n\
      \            ((list n) (lambda (results)\n\
      \                        (kanren:take (list_to_integer n) results))))))\n\
      \    (kanren:pretty-print %s))"
      (run ~query ~consume:"take-fn")
  in
  let main = "(defun main (args)\n" ^ add_paths ^ body ^ ")\n" in
  persist filename @@ shebang ^ main

let create_file full_name body =
  Out_channel.with_open_text full_name (fun c ->
      Out_channel.output_string c body);
  Unix.chmod full_name 0o755
