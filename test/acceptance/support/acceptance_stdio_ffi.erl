-module(acceptance_stdio_ffi).
-export([close_output/0]).
-on_load(load/0).
load() ->
    case os:getenv("VP_ACCEPTANCE_STDIO_NIF") of
        false -> ok;
        Path -> erlang:load_nif(Path, 0)
    end.
close_output() -> erlang:nif_error(not_loaded).
