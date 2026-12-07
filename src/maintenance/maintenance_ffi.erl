-module(maintenance_ffi).
-include_lib("kernel/include/file.hrl").
-export([rotate/3]).

rotate(Path, Limit, Keep) ->
    try
        case file:read_link_info(Path) of
            {error, enoent} -> {ok, nil};
            {ok, #file_info{type = regular, size = Size}} when Size < Limit ->
                {ok, nil};
            {ok, #file_info{type = regular, size = Size, inode = Inode}} ->
                {ok, File} = file:open(Path, [read, write, raw, binary]),
                try
                    {ok, #file_info{inode = Inode, size = Size}} = file:read_file_info(File),
                    {ok, Tail} = file:pread(File, Size - Keep, Keep),
                    Old = <<Path/binary, ".previous">>,
                    true = safe_previous(file:read_link_info(Old)),
                    Temporary = <<Old/binary, ".", (tooling_system_ffi:unique())/binary>>,
                    try
                        ok = file:write_file(Temporary, Tail, [raw, binary, exclusive, sync]),
                        ok = file:change_mode(Temporary, 8#600),
                        ok = file:rename(Temporary, Old)
                    after file:delete(Temporary) end,
                    case file:read_file_info(File) of
                        {ok, #file_info{inode = Inode, size = Size}} ->
                            {ok, 0} = file:position(File, bof),
                            ok = file:truncate(File),
                            {ok, nil};
                        _ -> {ok, nil}
                    end
                after file:close(File) end;
            _ -> {error, <<"Unexpected app log path">>}
        end
    catch _:_ -> {error, <<"Could not rotate the app-owned log">>} end.

safe_previous({error, enoent}) -> true;
safe_previous({ok, #file_info{type = regular}}) -> true;
safe_previous(_) -> false.
