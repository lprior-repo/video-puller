-module(video_puller_platform_ffi).
-include_lib("kernel/include/file.hrl").
-export([is_windows/0, normalize_path/1, path_key/1, is_absolute/1,
         absolute_path/1, dirname/1, basename/1, join/2, find_executable/1,
         windows_command/1, sync_directory/1, sync_file/1, publish_directory/2]).

is_windows() -> element(1, os:type()) =:= win32.

normalize_path(Path) ->
    binary:replace(unicode:characters_to_binary(Path), <<"\\">>, <<"/">>, [global]).

path_key(Path) ->
    Normal = normalize_path(Path),
    case is_windows() of
        true -> unicode:characters_to_binary(string:casefold(unicode:characters_to_list(Normal)));
        false -> Normal
    end.

is_absolute(Path) ->
    case normalize_path(Path) of
        <<"/", _/binary>> -> true;
        <<Drive, ":/", _/binary>> when Drive >= $A, Drive =< $Z -> true;
        <<Drive, ":/", _/binary>> when Drive >= $a, Drive =< $z -> true;
        _ -> false
    end.

absolute_path(Path) ->
    Normal = trim_directory_separator(normalize_path(Path)),
    case is_absolute(Normal) of
        true -> Normal;
        false -> normalize_path(filename:absname(unicode:characters_to_list(Normal)))
    end.

trim_directory_separator(<<"/">> = Root) -> Root;
trim_directory_separator(<<Drive, ":/">> = Root) when
        (Drive >= $A andalso Drive =< $Z) orelse (Drive >= $a andalso Drive =< $z) -> Root;
trim_directory_separator(Path) when byte_size(Path) > 1 ->
    case binary:last(Path) of
        $/ -> trim_directory_separator(binary:part(Path, 0, byte_size(Path) - 1));
        _ -> Path
    end;
trim_directory_separator(Path) -> Path.

dirname(Path) ->
    Normal = normalize_path(Path),
    case binary:matches(Normal, <<"/">>) of
        [] -> <<".">>;
        Matches ->
            {Pos, _} = lists:last(Matches),
            case Pos of
                0 -> <<"/">>;
                2 -> case Normal of
                    <<Drive, ":/", _/binary>> -> <<Drive, ":/">>;
                    _ -> binary:part(Normal, 0, Pos)
                end;
                _ -> binary:part(Normal, 0, Pos)
            end
    end.

basename(Path) ->
    Parts = binary:split(normalize_path(Path), <<"/">>, [global]),
    lists:last(Parts).

join(Parent, Child) ->
    C = normalize_path(Child),
    case is_absolute(C) of
        true -> C;
        false ->
            P = normalize_path(Parent),
            case P of
                <<>> -> C;
                _ -> case binary:last(P) of
                    $/ -> <<P/binary, C/binary>>;
                    _ -> <<P/binary, "/", C/binary>>
                end
            end
    end.

find_executable(Name0) ->
    Name = unicode:characters_to_list(Name0),
    case os:find_executable(Name) of
        false -> {error, <<"Executable not found: ", (unicode:characters_to_binary(Name))/binary>>};
        Path -> {ok, normalize_path(Path)}
    end.

windows_command(Args) ->
    case code:priv_dir(video_puller) of
        {error, _} -> {error, <<"Cannot locate Windows platform helper">>};
        Priv ->
            Helper = filename:join([Priv, "windows", "vp-platform.exe"]),
            try open_port({spawn_executable, Helper}, [binary, exit_status, use_stdio,
                    stderr_to_stdout, hide, {args, [unicode:characters_to_list(A) || A <- Args]}]) of
                Port -> collect(Port, [], erlang:monotonic_time(millisecond) + 10000)
            catch _:_ -> {error, <<"Cannot start Windows platform helper">>} end
    end.

collect(Port, Acc, Deadline) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {Port, {data, Data}} -> collect(Port, [Data | Acc], Deadline);
        {Port, {exit_status, 0}} ->
            {ok, unicode:characters_to_binary(string:trim(iolist_to_binary(lists:reverse(Acc))))};
        {Port, {exit_status, _}} -> {error, <<"Windows filesystem operation failed">>}
    after Remaining ->
        catch port_close(Port),
        {error, <<"Windows filesystem operation timed out">>}
    end.

%% Windows flushes files through a write-through handle. POSIX directory fsync
%% is not available there; never turn a failed file flush into a successful one.
sync_file(Path) ->
    case is_windows() of
        true -> as_file_result(windows_command([<<"sync-file">>, unicode:characters_to_binary(Path)]));
        false ->
            case file:open(Path, [read, raw, binary]) of
                {ok, Io} -> Result = file:sync(Io), _ = file:close(Io), Result;
                Error -> Error
            end
    end.

sync_directory(Path) ->
    case is_windows() of
        true -> case file:read_link_info(Path) of
            {ok, #file_info{type = directory}} -> ok;
            {ok, _} -> {error, enotdir};
            Error -> Error
        end;
        false ->
            case file:open(Path, [read, raw, directory]) of
                {ok, Io} -> Result = file:sync(Io), _ = file:close(Io), Result;
                Error -> Error
            end
    end.

publish_directory(Source, Destination) ->
    case is_windows() of
        true -> as_file_result(windows_command([<<"publish-directory">>,
            unicode:characters_to_binary(Source), unicode:characters_to_binary(Destination)]));
        false -> file:rename(Source, Destination)
    end.

as_file_result({ok, _}) -> ok;
as_file_result({error, _} = Error) -> Error.
