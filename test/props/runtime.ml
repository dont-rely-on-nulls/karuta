(* Calls the compiled runtime from properties. One Erlang process serves every
   call, because starting one per case would dominate the run time. *)

type argument = Known of int | Unknown

(* [Partial] holds the answers found before the time limit. *)
type outcome =
  | Answers of int list list
  | Partial of int list list
  | Crashed of string

let show_argument = function Known n -> string_of_int n | Unknown -> "_"

let show_call name arguments =
  Printf.sprintf "%s[%s]" name
    (String.concat ", " (List.map show_argument arguments))

(* Reads {Name, Arguments, Limit, Milliseconds}, with u for an unknown, and
   replies with one line holding the values of the unknowns in each answer. *)
let server =
  {|
  Goal = fun
    Goal([], Known, _, Name) -> apply(karuta, Name, lists:reverse(Known));
    Goal([u | Rest], Known, I, Name) ->
      kanren:'call-with-fresh'(fun(V) ->
        kanren:'query-variable'(V, I, Goal(Rest, [V | Known], I + 1, Name))
      end);
    Goal([N | Rest], Known, I, Name) -> Goal(Rest, [N | Known], I, Name)
  end,
  Search = fun
    Search(_, 0, _) -> ok;
    Search(Stream, N, Found) ->
      case kanren:pull(Stream) of
        {ok, Answer, Next} ->
          Found([integer_to_list(V) || {_, V} <- lists:sort(maps:to_list(Answer))]),
          Search(Next, N - 1, Found);
        {error, 'no-result'} -> ok
      end
  end,
  Collect = fun Collect(Pid, Ref, Timer, Found) ->
    receive
      {Pid, Answer} -> Collect(Pid, Ref, Timer, [Answer | Found]);
      {'DOWN', Ref, _, _, normal} -> {"answers", Found};
      {'DOWN', Ref, _, _, Reason} -> {"crashed", Reason};
      Timer -> exit(Pid, kill), erlang:demonitor(Ref, [flush]), {"partial", Found}
    end
  end,
  Serve = fun Serve() ->
    case io:read('') of
      {ok, {Name, Arguments, Limit, Milliseconds}} ->
        Me = self(),
        {Pid, Ref} = spawn_monitor(fun() ->
          process_flag(max_heap_size, #{size => 20000000, error_logger => false}),
          Search(kanren:'run-lazy'(#{}, Goal(Arguments, [], 1, Name)), Limit,
                 fun(Answer) -> Me ! {self(), Answer} end)
        end),
        Timer = make_ref(),
        Alarm = erlang:send_after(Milliseconds, Me, Timer),
        case Collect(Pid, Ref, Timer, []) of
          {"crashed", Reason} -> io:format("crashed ~0p~n", [Reason]);
          {Tag, Found} ->
            Lines = [lists:join(",", Answer) || Answer <- lists:reverse(Found)],
            io:format("~s ~s~n", [Tag, lists:join(";", ["." ++ L || L <- Lines])])
        end,
        erlang:cancel_timer(Alarm),
        Serve();
      eof -> halt()
    end
  end,
  logger:set_primary_config(level, none),
  Serve().|}

let directory =
  Filename.(
    concat
      (dirname (dirname (dirname (Unix.realpath Sys.executable_name))))
      "runtime")

let connection =
  lazy
    (Unix.open_process_args "erl"
       [| "erl"; "-noshell"; "-pa"; directory; "-eval"; server |])

let parse_answers text =
  String.split_on_char ';' text
  |> List.filter (( <> ) "")
  |> List.map (fun answer ->
      String.sub answer 1 (String.length answer - 1)
      |> String.split_on_char ','
      |> List.filter (( <> ) "")
      |> List.map int_of_string)

(* Up to [limit] answers, each listing the values of the unknowns in order. *)
let call ?(milliseconds = 2_000) ~limit name arguments =
  let input, output = Lazy.force connection in
  let argument = function Known n -> string_of_int n | Unknown -> "u" in
  Printf.fprintf output "{%s, [%s], %d, %d}.\n%!" name
    (String.concat ", " (List.map argument arguments))
    limit milliseconds;
  let reply = input_line input in
  let tag, rest =
    match String.index_opt reply ' ' with
    | Some i ->
        ( String.sub reply 0 i,
          String.sub reply (i + 1) (String.length reply - i - 1) )
    | None -> (reply, "")
  in
  match tag with
  | "answers" -> Answers (parse_answers rest)
  | "partial" -> Partial (parse_answers rest)
  | _ -> Crashed rest
