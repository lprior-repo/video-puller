-module(channel_import_concurrency_test).
-include_lib("eunit/include/eunit.hrl").

concurrent_adds_share_the_reconciler_lock_and_keep_both_channels_test() ->
    Root = filename:absname(".channel-import-concurrency-" ++ integer_to_list(erlang:unique_integer([positive]))),
    Path = unicode:characters_to_binary(filename:join(Root, "channels.txt")),
    ok = filelib:ensure_dir(unicode:characters_to_list(Path)),
    ok = file:write_file(Path, <<"Keep = https://www.youtube.com/@keep\n">>),
    Key = video_puller_platform_ffi:path_key(video_puller_platform_ffi:absolute_path(Path)),
    Lock = {{channel_import_ffi, Key}, self()},
    true = global:set_lock(Lock, [node()], 0),
    Parent = self(),
    Ref = make_ref(),
    Workers = [spawn_monitor(fun() ->
        Parent ! {Ref, ready},
        Result = 'engine@channel_import':add_desired_channels([{channel, none, Url}], Path),
        Parent ! {Ref, Result}
    end) || Url <- [<<"https://www.youtube.com/@first">>, <<"https://www.youtube.com/@second">>]],
    try
        receive {Ref, ready} -> ok after 1000 -> error(worker_did_not_start) end,
        receive {Ref, ready} -> ok after 1000 -> error(worker_did_not_start) end,
        %% Even the first transaction cannot bypass another owner's lock.
        receive {Ref, _Premature} -> error(update_bypassed_lock) after 100 -> ok end,
        true = global:del_lock(Lock, [node()]),
        receive {Ref, Result1} -> ?assertMatch({ok, _}, Result1) after 4000 -> error(first_update_timed_out) end,
        receive {Ref, Result2} -> ?assertMatch({ok, _}, Result2) after 4000 -> error(second_update_timed_out) end,
        {ok, Channels} = 'engine@channel_import':read_desired_channels(Path),
        ?assertEqual(lists:sort([<<"https://www.youtube.com/@keep">>, <<"https://www.youtube.com/@first">>, <<"https://www.youtube.com/@second">>]),
            lists:sort([Url || {channel, _, Url} <- Channels]))
    after
        global:del_lock(Lock, [node()]),
        [begin exit(Pid, kill), erlang:demonitor(Monitor, [flush]) end || {Pid, Monitor} <- Workers],
        file:del_dir_r(Root)
    end.
