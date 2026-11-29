-module(jellyfin_http_test).
-include_lib("eunit/include/eunit.hrl").

request_uses_header_auth_and_does_not_follow_redirects_test() ->
    Requests = with_api([{302, [{"Location", "http://127.0.0.1:1/leak"}], <<>>}], fun(Base) ->
        ?assertMatch({error, _}, jellyfin_ffi:request(Base, <<"fixture-token">>, <<"GET">>, <<"/Items?ParentId=library">>))
    end),
    [Request] = Requests,
    [FirstLine | _] = binary:split(Request, <<"\r\n">>, [global]),
    ?assertEqual(nomatch, binary:match(FirstLine, <<"fixture-token">>)),
    ?assertNotEqual(nomatch, binary:match(string:lowercase(Request), <<"x-emby-token: fixture-token">>)).

watched_deletion_is_opt_in_and_excludes_active_and_resuming_items_test() ->
    Responses = [{200, [], libraries()}, {200, [], inventory()}, {200, [], <<"[{\"NowPlayingItem\":{\"Id\":\"active\"}}]">>}],
    Requests = with_api(Responses, fun(_Base) ->
        ?assertEqual({ok, none}, 'infra@jellyfin':watched_video_paths_result()),
        os:putenv("JELLYFIN_DELETE_WATCHED", "true"),
        ?assertEqual({ok, {some, [<<"D:/Media/Done.mp4">>]}}, 'infra@jellyfin':watched_video_paths_result())
    end),
    [_LibraryRequest, ItemsRequest, SessionRequest] = Requests,
    ?assertNotEqual(nomatch, binary:match(ItemsRequest, <<"ParentId=library">>)),
    ?assertNotEqual(nomatch, binary:match(ItemsRequest, <<"UserId=user">>)),
    ?assertNotEqual(nomatch, binary:match(SessionRequest, <<"GET /Sessions ">>)).

pressure_snapshot_protects_partial_rewatches_and_active_sessions_test() ->
    _ = with_api([{200, [], libraries()}, {200, [], inventory()}, {200, [], <<"[{\"NowPlayingItem\":{\"Id\":\"active\"}}]">>}], fun(_Base) ->
        ?assertEqual({ok, {some, [<<"D:/Media/Resume.mp4">>, <<"D:/Media/Active.mp4">>]}},
            'infra@jellyfin':cleanup_protected_paths_result())
    end).

malformed_session_snapshot_never_returns_watched_candidates_test() ->
    _ = with_api([{200, [], libraries()}, {200, [], inventory()}, {200, [], <<"{}">>}], fun(_Base) ->
        os:putenv("JELLYFIN_DELETE_WATCHED", "true"),
        ?assertMatch({error, _}, 'infra@jellyfin':watched_video_paths_result())
    end).

private_key_file_is_read_locally_and_refresh_is_library_scoped_test() ->
    TokenPath = filename:absname(".jellyfin-test-token-" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = file:write_file(TokenPath, <<"fixture-file-token\n">>),
    try
        [Request] = with_api([{204, [], <<>>}], fun(_Base) ->
            os:unsetenv("JELLYFIN_API_KEY"),
            os:putenv("JELLYFIN_API_KEY_FILE", TokenPath),
            ?assertEqual({ok, nil}, 'infra@jellyfin':refresh_library_result(30000)),
            ?assertEqual({ok, nil}, 'infra@jellyfin':refresh_library_result(30000))
        end),
        ?assertNotEqual(nomatch, binary:match(Request, <<"POST /Items/library/Refresh?">>)),
        ?assertEqual(nomatch, binary:match(Request, <<"/Library/Refresh">>)),
        ?assertNotEqual(nomatch, binary:match(string:lowercase(Request), <<"x-emby-token: fixture-file-token">>))
    after
        file:delete(TokenPath)
    end.

missing_credential_file_blocks_cleanup_test() ->
    _ = with_api([], fun(_Base) ->
        os:unsetenv("JELLYFIN_API_KEY"),
        os:putenv("JELLYFIN_API_KEY_FILE", "missing-jellyfin-test-credential"),
        os:putenv("JELLYFIN_DELETE_WATCHED", "true"),
        ?assertMatch({error, _}, 'infra@jellyfin':watched_video_paths_result()),
        ?assertMatch({error, _}, 'infra@jellyfin':cleanup_protected_paths_result())
    end).

wrong_library_root_never_returns_a_cleanup_snapshot_test() ->
    _ = with_api([{200, [], <<"[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:/Other\"]}]">>}], fun(_Base) ->
        ?assertMatch({error, _}, 'infra@jellyfin':cleanup_protected_paths_result())
    end).

libraries() ->
    <<"[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:/Media\"]}]">>.

inventory() ->
    <<"{\"Items\":["
      "{\"Id\":\"done\",\"Name\":\"Done\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Done.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":0}},"
      "{\"Id\":\"resume\",\"Name\":\"Resume\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Resume.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":100}},"
      "{\"Id\":\"active\",\"Name\":\"Active\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Active.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":0}}"
      "],\"TotalRecordCount\":3,\"StartIndex\":0}">>.

with_api(Responses, Fun) ->
    {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127, 0, 0, 1}}, {reuseaddr, true}]),
    {ok, {_, Port}} = inet:sockname(Listen),
    Base = list_to_binary("http://127.0.0.1:" ++ integer_to_list(Port)),
    Parent = self(),
    Ref = make_ref(),
    Worker = spawn(fun() -> serve(Listen, Responses, Parent, Ref) end),
    Names = ["JELLYFIN_URL", "JELLYFIN_API_KEY", "JELLYFIN_API_KEY_FILE",
        "JELLYFIN_LIBRARY_ID", "JELLYFIN_USER_ID", "JELLYFIN_DELETE_WATCHED", "LIBRARY_DIR"],
    Saved = [{Name, os:getenv(Name)} || Name <- Names],
    os:putenv("JELLYFIN_URL", binary_to_list(Base)),
    os:putenv("JELLYFIN_API_KEY", "fixture-token"),
    os:unsetenv("JELLYFIN_API_KEY_FILE"),
    os:putenv("JELLYFIN_LIBRARY_ID", "library"),
    os:putenv("JELLYFIN_USER_ID", "user"),
    os:unsetenv("JELLYFIN_DELETE_WATCHED"),
    os:putenv("LIBRARY_DIR", "D:/Media"),
    try
        Fun(Base),
        [receive {Ref, Request} -> Request after 2000 -> error(mock_server_timeout) end || _ <- Responses]
    after
        gen_tcp:close(Listen),
        exit(Worker, kill),
        persistent_term:erase({jellyfin_ffi, refresh, Base, <<"library">>}),
        lists:foreach(fun
            ({Name, false}) -> os:unsetenv(Name);
            ({Name, Value}) -> os:putenv(Name, Value)
        end, Saved)
    end.

serve(_Listen, [], _Parent, _Ref) -> ok;
serve(Listen, [{Code, Headers, Body} | Rest], Parent, Ref) ->
    case gen_tcp:accept(Listen, 5000) of
        {ok, Socket} ->
            {ok, Request} = receive_headers(Socket, <<>>),
            Parent ! {Ref, Request},
            Response = ["HTTP/1.1 ", integer_to_list(Code), " Test\r\n",
                [[Name, ": ", Value, "\r\n"] || {Name, Value} <- Headers],
                "Content-Length: ", integer_to_list(byte_size(Body)),
                "\r\nContent-Type: application/json\r\nConnection: close\r\n\r\n", Body],
            ok = gen_tcp:send(Socket, Response),
            gen_tcp:close(Socket),
            serve(Listen, Rest, Parent, Ref);
        _ -> ok
    end.

receive_headers(Socket, Acc) when byte_size(Acc) < 65536 ->
    case binary:match(Acc, <<"\r\n\r\n">>) of
        nomatch ->
            case gen_tcp:recv(Socket, 0, 5000) of
                {ok, More} -> receive_headers(Socket, <<Acc/binary, More/binary>>);
                Error -> Error
            end;
        _ -> {ok, Acc}
    end;
receive_headers(_, _) -> {error, too_large}.
