-module(http_fixture_ffi).
-export([listen/0, accept/1, receive_bytes/1, send_bytes/2, close/1]).

listen() ->
    case gen_tcp:listen(0, [binary, {active, false}, {ip, {127,0,0,1}}, {reuseaddr, true}]) of
        {ok, Socket} ->
            {ok, {_, Port}} = inet:sockname(Socket),
            {ok, {Socket, Port}};
        {error, _} -> {error, nil}
    end.
accept(Socket) -> result(gen_tcp:accept(Socket, 5000)).
receive_bytes(Socket) -> result(gen_tcp:recv(Socket, 0, 5000)).
send_bytes(Socket, Bytes) ->
    case gen_tcp:send(Socket, Bytes) of ok -> {ok, nil}; _ -> {error, nil} end.
close(Socket) -> gen_tcp:close(Socket), nil.
result({ok, Value}) -> {ok, Value};
result(_) -> {error, nil}.
