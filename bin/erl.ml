open Lib

let read_exports file =
  Posix.run_process
    [|
      "erl";
      "-noinput";
      "-eval";
      "io:format(\"~ts~n\", [kanren:'pretty-print-term'(beam_lib:chunks(\""
      ^ file ^ "\", [exports]))])";
      "-s";
      "erlang";
      "halt";
    |]
  |> Parser.init file |> Parser.expr
