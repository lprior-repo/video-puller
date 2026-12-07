-module(channel_import_ffi).
-export([with_lock/2]).

%% Serialize the existing desired/active read-modify-write transaction across
%% web requests and the reconciler. Finite retries make contention an explicit
%% retryable failure; callers never receive success for an unperformed update.
with_lock(Path, Action) ->
    Key = video_puller_platform_ffi:path_key(video_puller_platform_ffi:absolute_path(Path)),
    case global:trans({{?MODULE, Key}, self()}, Action, [node()], 3) of
        aborted -> {error, <<"Your channels are being updated. Please try again in a moment.">>};
        Result -> Result
    end.
