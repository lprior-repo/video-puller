-module(acceptance_driver_ffi).
-export([start/3, exchange/3, stop/1]).

start(Executable, Arguments, Directory) ->
    Owner = self(),
    Ref = make_ref(),
    {Pid, Monitor} = spawn_monitor(fun() ->
        Watch = monitor(process, Owner),
        try
            Path = case os:find_executable(unicode:characters_to_list(Executable)) of
                false -> unicode:characters_to_list(Executable);
                Found -> Found
            end,
            Port = open_port({spawn_executable, Path},
                [binary, exit_status, use_stdio, {line, 16777216},
                 {cd, unicode:characters_to_list(Directory)},
                 {args, [unicode:characters_to_list(A) || A <- Arguments]}]),
            Owner ! {Ref, ready},
            try loop(Port, Owner, Watch) after catch port_close(Port) end
        catch Class:Reason ->
            Owner ! {Ref, {error, diagnostic(Class, Reason)}}
        end
    end),
    receive
        {Ref, ready} -> demonitor(Monitor, [flush]), {ok, Pid};
        {Ref, Error} -> demonitor(Monitor, [flush]), Error;
        {'DOWN', Monitor, process, Pid, Reason} -> {error, diagnostic(exit, Reason)}
    after 10000 ->
        exit(Pid, kill), demonitor(Monitor, [flush]),
        {error, <<"External driver did not start within 10 seconds">>}
    end.

exchange(Pid, Request, Timeout) when Timeout > 0, Timeout =< 660000 ->
    Monitor = monitor(process, Pid),
    Ref = make_ref(),
    Pid ! {call, self(), Ref, Request, Timeout},
    receive
        {Ref, Reply} -> demonitor(Monitor, [flush]), Reply;
        {'DOWN', Monitor, process, Pid, Reason} -> {error, diagnostic(exit, Reason)}
    after Timeout + 1000 ->
        exit(Pid, kill), demonitor(Monitor, [flush]),
        {error, <<"External driver request timed out">>}
    end;
exchange(_, _, _) -> {error, <<"Driver timeout must be between 1 and 660000 milliseconds">>}.

loop(Port, Owner, Watch) ->
    receive
        {call, Caller, Ref, Request, Timeout} ->
            true = port_command(Port, [Request, <<"\n">>]),
            case receive_line(Port, Owner, Watch, Timeout) of
                {ok, Line} -> Caller ! {Ref, {ok, Line}}, loop(Port, Owner, Watch);
                {error, _} = Error -> Caller ! {Ref, Error}
            end;
        {stop, Caller, Ref} -> Caller ! {Ref, stopped};
        {'DOWN', Watch, process, Owner, _} -> ok;
        {Port, {exit_status, _}} -> ok
    end.

receive_line(Port, Owner, Watch, Timeout) ->
    receive
        {Port, {data, {eol, Line}}} -> {ok, Line};
        {Port, {data, {noeol, _}}} -> {error, <<"External driver response exceeds 16 MiB">>};
        {Port, {exit_status, Code}} -> {error, diagnostic(driver_exit, Code)};
        {'DOWN', Watch, process, Owner, _} -> {error, <<"Driver owner exited">>};
        {stop, Caller, Ref} -> Caller ! {Ref, stopped}, {error, <<"Driver stopped">>}
    after Timeout -> {error, <<"External driver response timed out">>}
    end.

stop(Pid) ->
    Ref = make_ref(),
    Watch = monitor(process, Pid),
    Pid ! {stop, self(), Ref},
    receive
        {Ref, stopped} -> demonitor(Watch, [flush]);
        {'DOWN', Watch, process, Pid, _} -> ok
    after 2000 -> exit(Pid, kill), demonitor(Watch, [flush])
    end,
    nil.

diagnostic(Class, Reason) ->
    unicode:characters_to_binary(io_lib:format("~p: ~p", [Class, Reason])).
