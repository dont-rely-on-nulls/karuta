open Shared.Compiler

type payload = {
  persist : Persist.raw;
  sakura : Options.sakura option;
  filename : string;
  root_module : string;
  imports : string FT.t;
}

let emit { persist; sakura; filename; root_module; imports } =
  let shebang = "#!/usr/bin/env lfescript\n\n" in
  let config_map =
    match sakura with
    | None -> "(map)"
    | Some { address; port; _ } ->
        Printf.sprintf "(map 'db_port %d 'db_address \"%s\" 'db_root '|%s|)"
          port address root_module
  in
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
      \            ((list 'inf) (fun kanren:take-all 1))\n\
      \            ((list n) (lambda (results)\n\
      \                        (kanren:take (list_to_integer n) results))))))\n\
      \    (kanren:pretty-print (funcall take-fn (kanren:run-lazy %s %s))))"
      config_map query
  in
  let main = "(defun main (args)\n" ^ add_paths ^ body ^ ")\n" in
  persist filename @@ shebang ^ main

let create_file full_name body =
  Out_channel.with_open_text full_name (fun c ->
      Out_channel.output_string c body);
  Unix.chmod full_name 0o755
