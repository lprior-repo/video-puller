-module(jellyfin_ffi).
-export([request/4, reserve_refresh/3]).

request(Base, Token, Method, Path) ->
    try
        {ok, _} = application:ensure_all_started(inets),
        {ok, _} = application:ensure_all_started(ssl),
        Url = unicode:characters_to_list(<<Base/binary, Path/binary>>),
        Headers = [{"X-Emby-Token", binary_to_list(Token)}, {"Accept", "application/json"}],
        {Verb, Request} = case Method of
            <<"GET">> -> {get, {Url, Headers}};
            <<"POST">> -> {post, {Url, Headers, "application/json", <<>>}}
        end,
        BaseOptions = [{timeout, 5000}, {connect_timeout, 3000}, {autoredirect, false}],
        Options = case Base of
            <<"https://", _/binary>> ->
                [{ssl, [{verify, verify_peer}, {cacerts, public_key:cacerts_get()},
                    {customize_hostname_check, [{match_fun, public_key:pkix_verify_hostname_match_fun(https)}]}]} | BaseOptions];
            _ -> BaseOptions
        end,
        case httpc:request(Verb, Request, Options, [{body_format, binary}]) of
            {ok, {{_, Code, _}, _, Body}} when Code >= 200, Code < 300,
                    byte_size(Body) =< 16777216 -> {ok, Body};
            {ok, {{_, 401, _}, _, _}} -> {error, <<"Jellyfin rejected the API credential">>};
            {ok, {{_, 403, _}, _, _}} -> {error, <<"Jellyfin API credential lacks permission">>};
            {ok, {{_, _, _}, _, _}} -> {error, <<"Jellyfin API request failed">>};
            _ -> {error, <<"Jellyfin server unavailable">>}
        end
    catch
        _:_ -> {error, <<"Jellyfin server unavailable">>}
    end.

reserve_refresh(Base, Library, CooldownMs) ->
    Key = {?MODULE, refresh, Base, Library},
    Lock = {Key, self()},
    Now = erlang:monotonic_time(millisecond),
    case global:trans(Lock, fun() ->
        case persistent_term:get(Key, undefined) of
            Until when is_integer(Until), Now < Until -> false;
            _ ->
                persistent_term:put(Key, Now + max(30000, CooldownMs)),
                true
        end
    end) of
        true -> {ok, true};
        false -> {ok, false};
        aborted -> {error, <<"Jellyfin library refresh gate unavailable">>}
    end.
