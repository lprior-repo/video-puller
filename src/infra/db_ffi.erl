-module(db_ffi).
-export([open_utf8/1]).

%% esqlite 0.9's NIF extracts its filename list with ERL_NIF_LATIN1, then
%% passes those bytes to sqlite3_open, whose filename encoding is UTF-8.
%% A Unicode code-point list corrupts accented paths and rejects CJK paths.
%% Keep Gleam's UTF-8 bytes intact while preserving sqlight's result types.
open_utf8(Path) when is_binary(Path) ->
    case esqlite3:open(binary_to_list(Path)) of
        {ok, Connection} -> {ok, Connection};
        {error, Code} ->
            {error, {sqlight_error, sqlight:error_code_from_int(Code), <<>>, -1}}
    end.
