-module(tooling_system_ffi).
-include_lib("kernel/include/file.hrl").
-include_lib("xmerl/include/xmerl.hrl").
-export([run/6, temp_directory/1, free_port/0, sha256/1, request/3, request_with/5, parse_xml/1,
         monotonic_ms/0, utc_timestamp/0, protect/2, environment/0, arguments/0,
         change_mode/2, file_mode/1, owner_uid/1, current_uid/0, acquire_lock/1,
         release_lock/1, exclusive_write/2, read_link/1, unique/0, attempt/1, pid/0, sleep/1, read_prefix/2]).

text(Value) -> unicode:characters_to_list(Value).
bin(Value) ->
    case unicode:characters_to_binary(Value) of
        Binary when is_binary(Binary) -> Binary;
        _ -> <<"[non-UTF-8 text]">>
    end.
error_text(Reason) -> bin(file:format_error(Reason)).
unit(ok) -> {ok, nil};
unit({error, Why}) -> {error, error_text(Why)}.

run(Executable, Args, Cwd, Env, Input, Timeout) ->
    case os:find_executable(text(Executable)) of
        false -> {error, <<"Executable is unavailable">>};
        Path ->
            Options = [binary, exit_status, use_stdio, stderr_to_stdout, hide,
                {args, [text(A) || A <- Args]}, {env, [{text(K), text(V)} || {K,V} <- Env]}] ++
                case Cwd of <<>> -> []; _ -> [{cd, text(Cwd)}] end,
            try open_port({spawn_executable, Path}, Options) of
                Port ->
                    case Input of <<>> -> ok; _ -> port_command(Port, Input) end,
                    collect(Port, [], 0, monotonic_ms() + Timeout)
            catch _:_ -> {error, <<"Cannot start command">>} end
    end.

collect(Port, Acc, Size, Deadline) ->
    Remaining = max(0, Deadline - monotonic_ms()),
    receive
        {Port, {data, Data}} when Size + byte_size(Data) =< 16777216 ->
            collect(Port, [Data | Acc], Size + byte_size(Data), Deadline);
        {Port, {data, _}} ->
            shell_ffi:kill_port_tree(Port), catch port_close(Port),
            {error, <<"Command output limit exceeded">>};
        {Port, {exit_status, Code}} ->
            {ok, {command_result, Code, bin(iolist_to_binary(lists:reverse(Acc)))}}
    after Remaining ->
        shell_ffi:kill_port_tree(Port), catch port_close(Port),
        {error, <<"Command deadline exceeded">>}
    end.

temp_directory(Prefix) ->
    Base = case os:getenv("TMPDIR") of false -> case os:getenv("TEMP") of false -> "/tmp"; T -> T end; T -> T end,
    Path = filename:join(Base, text(Prefix) ++ text(unique())),
    case file:make_dir(Path) of
        ok -> case file:change_mode(Path, 8#700) of ok -> {ok, bin(Path)}; {error, E} -> {error, error_text(E)} end;
        {error, Why} -> {error, error_text(Why)}
    end.

free_port() ->
    {ok, Socket} = gen_tcp:listen(0, [{ip, {127,0,0,1}}, {active, false}]),
    {ok, Port} = inet:port(Socket), ok = gen_tcp:close(Socket), Port.

sha256(Path) ->
    case file:open(Path, [read, raw, binary]) of
        {ok, Io} -> try hash_loop(Io, crypto:hash_init(sha256)) after file:close(Io) end;
        {error, Why} -> {error, error_text(Why)}
    end.
hash_loop(Io, Context) ->
    case file:read(Io, 1048576) of
        {ok, Bytes} -> hash_loop(Io, crypto:hash_update(Context, Bytes));
        eof -> {ok, binary:encode_hex(crypto:hash_final(Context), lowercase)};
        {error, Why} -> {error, error_text(Why)}
    end.

request(Url, Headers, Timeout) ->
    request_with(<<"GET">>, Url, Headers, <<>>, Timeout).

request_with(Method0, Url, Headers, Body, Timeout) ->
    _ = application:ensure_all_started(inets), _ = application:ensure_all_started(ssl),
    Options = [{timeout, Timeout}, {connect_timeout, Timeout}, {autoredirect, false}],
    Method = case string:uppercase(Method0) of <<"POST">> -> post; <<"PUT">> -> put; <<"PATCH">> -> patch; <<"DELETE">> -> delete; <<"HEAD">> -> head; _ -> get end,
    NativeHeaders = [{string:lowercase(text(K)),text(V)} || {K,V} <- Headers],
    Request = case Method of
        M when M =:= post; M =:= put; M =:= patch ->
            {text(Url), proplists:delete("content-type", NativeHeaders), proplists:get_value("content-type", NativeHeaders, "application/octet-stream"), Body};
        _ -> {text(Url), NativeHeaders}
    end,
    case httpc:request(Method, Request, Options, [{body_format, binary}]) of
        {ok, {{_, Code, _}, ResponseHeaders, ResponseBody}} ->
            {ok, {http_response, Code, ResponseBody, [{bin(K),bin(V)} || {K,V} <- ResponseHeaders]}};
        _ -> {error, <<"HTTP request failed">>}
    end.

parse_xml(Contents) ->
    try xmerl_scan:string(text(Contents), [{quiet, true}, {fetch_fun, fun(_, S) -> {ok, not_fetched, S} end}]) of
        {Root, _} -> {ok, xml_node(Root)}
    catch _:_ -> {error, <<"Invalid XML document">>} end.
xml_node(#xmlElement{name = Name, attributes = Attrs, content = Children}) ->
    {element, atom_to_binary(Name), [{atom_to_binary(A#xmlAttribute.name), bin(A#xmlAttribute.value)} || A <- Attrs],
        [xml_node(C) || C <- Children, is_record(C, xmlElement) orelse is_record(C, xmlText)]};
xml_node(#xmlText{value = Value}) -> {text, bin(Value)}.

monotonic_ms() -> erlang:monotonic_time(millisecond).
sleep(Milliseconds) -> timer:sleep(Milliseconds), nil.
utc_timestamp() -> bin(calendar:system_time_to_rfc3339(erlang:system_time(microsecond), [{unit,microsecond}, {offset,"Z"}])).
protect(Action, Cleanup) ->
    Outcome = try {ok, Action()} catch Class:Reason:Stack -> {raised, Class, Reason, Stack} end,
    case Outcome of
        {ok, Value} -> Cleanup(), Value;
        {raised, C, R, S} -> catch Cleanup(), erlang:raise(C, R, S)
    end.
attempt(Action) -> try Action(), {ok, nil} catch Class:Reason:Stack ->
    {error, bin(io_lib:format("~tp: ~tp~n~tp", [Class, Reason, lists:sublist(Stack, 8)]))} end.
pid() -> list_to_integer(os:getpid()).
environment() -> [{bin(K), bin(V)} || {K,V} <- os:env()].
arguments() -> [bin(A) || A <- init:get_plain_arguments()].
change_mode(Path, Mode) -> unit(file:change_mode(Path, Mode)).
file_mode(Path) -> case file:read_file_info(Path) of {ok, Info} -> {ok, Info#file_info.mode band 8#777}; {error,E} -> {error,error_text(E)} end.
owner_uid(Path) -> case file:read_file_info(Path) of {ok, Info} -> {ok, Info#file_info.uid}; {error,E} -> {error,error_text(E)} end.
current_uid() -> list_to_integer(string:trim(os:cmd("id -u"))).
unique() -> binary:encode_hex(crypto:strong_rand_bytes(12), lowercase).

acquire_lock(Path) ->
    {Program, Args} = case os:type() of
        {unix, darwin} -> {"lockf", ["-k", "-t", "0", text(Path)]};
        _ -> {"flock", ["-n", text(Path)]}
    end,
    case os:find_executable(Program) of
        false -> {error, <<"Native file-lock utility is unavailable">>};
        Exe ->
            Port = open_port({spawn_executable, Exe}, [binary, use_stdio, exit_status, stderr_to_stdout,
                {args, Args ++ ["/bin/sh", "-c", "printf 'locked\\n'; cat >/dev/null"]}]),
            receive
                {Port, {data, <<"locked\n">>}} -> {ok, Port};
                {Port, {exit_status, _}} -> {error, <<"A deployment is already running">>}
            after 3000 -> catch port_close(Port), {error, <<"Cannot acquire deployment lock">>}
            end
    end.
release_lock(Port) -> catch port_close(Port), nil.

exclusive_write(Path, Bytes) ->
    case file:open(Path, [write, raw, binary, exclusive]) of
        {ok, Io} -> try
            case file:change_mode(Path, 8#600) of
                ok -> case file:write(Io, Bytes) of ok -> unit(file:sync(Io)); Error -> unit(Error) end;
                Error -> unit(Error)
            end
        after file:close(Io) end;
        {error, Why} -> {error, error_text(Why)}
    end.
read_link(Path) ->
    case file:read_link(Path) of
        {ok, Target} -> {ok, {some, bin(Target)}};
        {error, einval} -> {ok, none};
        {error, enoent} -> {ok, none};
        {error, Why} -> {error, error_text(Why)}
    end.

read_prefix(Path, Length) ->
    case file:open(Path, [read, raw, binary]) of
        {ok, Io} -> try case file:read(Io, Length) of
            {ok, Bytes} -> {ok, Bytes}; eof -> {ok, <<>>}; {error,E} -> {error,error_text(E)}
        end after file:close(Io) end;
        {error,E} -> {error,error_text(E)}
    end.
