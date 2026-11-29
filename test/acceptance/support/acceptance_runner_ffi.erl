-module(acceptance_runner_ffi).
-export([run/1]).

run(Cases) ->
    Tests = [{unicode:characters_to_list(Name), {timeout, 600, Function}}
             || {Name, Function} <- Cases],
    case eunit:test(Tests, [verbose]) of
        ok -> nil;
        error -> erlang:halt(1)
    end.
