/// Collect evidence only for the configured Plex profile and managed section.
import domain/media_server
import engine/playback_completion.{type Progress}
import engine/playback_history
import engine/ytdl_sub
import envoy
import gleam/dict.{type Dict}
import gleam/erlang/process
import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/string
import gleam/time/timestamp
import infra/platform
import infra/plex_playback
import simplifile
import tooling/system

pub fn start() -> process.Pid {
  case
    media_server.from_env(),
    configured_number("PLEX_PLAYBACK_ACCOUNT_ID"),
    configured_number("PLEX_SECTION_ID")
  {
    Ok(media_server.Plex), Ok(account), Ok(section) ->
      process.spawn(fn() {
        let layout = ytdl_sub.layout_from_env()
        monitor(layout, account, section, dict.new())
      })
    _, _, _ -> process.spawn(fn() { process.sleep_forever() })
  }
}

fn configured_number(name: String) -> Result(Int, Nil) {
  envoy.get(name) |> result.try(int.parse)
}

fn monitor(
  layout: ytdl_sub.Layout,
  account: Int,
  section: Int,
  previous: Dict(String, Progress),
) -> Nil {
  process.sleep(1000)
  let next = case plex_playback.sessions() {
    Error(_) -> dict.new()
    Ok(sessions) -> {
      let owned =
        list.filter(sessions, fn(session) {
          session.account == account && session.section == section
        })
      let #(next, paths) =
        playback_completion.observe(previous, owned, system.monotonic_ms())
      list.each(paths, fn(path) { record(layout, path) })
      next
    }
  }
  monitor(layout, account, section, next)
}

fn record(layout: ytdl_sub.Layout, path: String) -> Nil {
  let prefix = platform.path_key(layout.library_dir) <> "/"
  case
    string.starts_with(platform.path_key(path), prefix)
    && simplifile.is_symlink(path) == Ok(False)
    && simplifile.is_file(path) == Ok(True)
  {
    False -> Nil
    True -> {
      let video = ytdl_sub.to_discovered_video(layout.library_dir, path)
      let #(watched_at, _) =
        timestamp.to_unix_seconds_and_nanoseconds(timestamp.system_time())
      case playback_history.record(layout.root, video.video_id, watched_at) {
        Ok(_) -> Nil
        Error(error) ->
          io.println("Plex playback evidence could not be stored: " <> error)
      }
    }
  }
}
