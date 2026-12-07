-module(media_recovery_ffi).
-export([hardlink/2]).

hardlink(Source, Destination) ->
    case file:make_link(Source, Destination) of
        ok -> {ok, nil};
        {error, _} -> {error, <<"Cannot safely archive episode on the media volume">>}
    end.
