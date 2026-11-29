/// Filesystem and executable boundaries shared by native Windows and Unix.
@external(erlang, "video_puller_platform_ffi", "is_windows")
pub fn is_windows() -> Bool

@external(erlang, "video_puller_platform_ffi", "normalize_path")
pub fn normalize_path(path: String) -> String

@external(erlang, "video_puller_platform_ffi", "path_key")
pub fn path_key(path: String) -> String

@external(erlang, "video_puller_platform_ffi", "is_absolute")
pub fn is_absolute(path: String) -> Bool

@external(erlang, "video_puller_platform_ffi", "absolute_path")
pub fn absolute_path(path: String) -> String

@external(erlang, "video_puller_platform_ffi", "dirname")
pub fn dirname(path: String) -> String

@external(erlang, "video_puller_platform_ffi", "basename")
pub fn basename(path: String) -> String

@external(erlang, "video_puller_platform_ffi", "join")
pub fn join(parent: String, child: String) -> String

@external(erlang, "video_puller_platform_ffi", "find_executable")
pub fn find_executable(name: String) -> Result(String, String)

@external(erlang, "video_puller_platform_ffi", "windows_command")
pub fn windows_command(args: List(String)) -> Result(String, String)
