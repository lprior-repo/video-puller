/// Best-effort Plex library refresh and metadata repair.
///
/// Plex is optional at runtime. These operations quietly do nothing when the
/// local server is unavailable or has no configured Plex token. Configure the
/// server URL and library section with `PLEX_URL` and `PLEX_SECTION_ID`.
import domain/media_server
import engine/media_info
import engine/ytdl_sub
import envoy
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/int
import gleam/io
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import gleam/time/timestamp
import infra/jellyfin
import infra/platform
import infra/plex_scan_policy
import simplifile

type EpisodeRow =
  #(String, String, String, String, String)

/// Ask the configured local Plex server to refresh its video library section.
pub fn refresh_library() -> Nil {
  let _ = current_refresh_library_result(scan_cooldown_ms())
  Nil
}

/// Plex scans asynchronously. Revisit titles after scans finish, including
/// while a poll is idle, so the final downloaded episode is enriched too.
pub fn start_title_sync(
  library_dir: String,
  trash_cleanup: fn(String) -> Result(Bool, String),
) -> process.Pid {
  case integration_configured() {
    True -> {
      process.spawn(fn() { title_sync_loop(library_dir, trash_cleanup, None) })
    }
    False -> process.spawn(fn() { process.sleep_forever() })
  }
}

fn title_sync_loop(
  library_dir: String,
  trash_cleanup: fn(String) -> Result(Bool, String),
  last_error: Option(String),
) -> Nil {
  process.sleep(30_000)
  let error = case current_library_videos_result() {
    Error(message) -> Some(message)
    Ok(videos) -> {
      cache_video_keys(videos)
      enrich_video_titles(library_dir, videos)
      let known = list.map(videos, fn(video) { video.1 })
      let files = ytdl_sub.list_library_media(library_dir)
      let scan_error = case needs_scan(files, known) {
        False -> None
        True ->
          case current_refresh_library_result(scan_cooldown_ms()) {
            // Ok includes a shared-gate suppression. Keep any prior error until
            // a later library read confirms that Plex indexed every file.
            Ok(_) -> last_error
            Error(message) -> Some(message)
          }
      }
      let trash = case media_server.from_env() {
        Ok(media_server.Plex) -> trash_cleanup(library_dir)
        _ -> Ok(False)
      }
      case trash {
        Ok(_) -> scan_error
        Error(message) ->
          case scan_error {
            Some(_) -> scan_error
            None -> Some(message)
          }
      }
    }
  }
  case error, last_error {
    Some(message), previous if previous != Some(message) ->
      io.println("Media library sync will retry: " <> message)
    None, Some(_) -> io.println("Media library sync recovered")
    _, _ -> Nil
  }
  title_sync_loop(library_dir, trash_cleanup, error)
}

fn scan_cooldown_ms() -> Int {
  let name = case media_server.from_env() {
    Ok(media_server.Jellyfin) -> "JELLYFIN_SCAN_COOLDOWN_SECONDS"
    _ -> "PLEX_SCAN_COOLDOWN_SECONDS"
  }
  plex_scan_policy.configured_cooldown_ms(case envoy.get(name) {
    Ok(value) -> Some(value)
    Error(_) -> None
  })
}

/// A download completed while Plex was unavailable must trigger a later scan.
pub fn needs_scan(files: List(String), indexed: List(String)) -> Bool {
  let known =
    indexed
    |> list.map(fn(path) { #(platform.path_key(path), True) })
    |> dict.from_list
  list.any(files, fn(path) { !dict.has_key(known, platform.path_key(path)) })
}

/// Update existing Plex video titles from adjacent yt-dlp info JSON sidecars.
///
/// Plex's TV episode scanner may initially derive a date-prefixed title from
/// the season/episode filename. The sidecar preserves the original YouTube
/// title, which this function restores for files Plex already knows about.
pub fn enrich_titles(library_dir: String) -> Nil {
  case current_library_videos_result() {
    Ok(videos) -> {
      cache_video_keys(videos)
      enrich_video_titles(library_dir, videos)
    }
    Error(_) -> Nil
  }
}

/// UI rendering uses the last successful Plex index without a network request.
pub fn cached_video_keys() -> Dict(String, String) {
  case simplifile.read(index_path()) {
    Ok(contents) ->
      json.parse(contents, decode.dict(decode.string, decode.string))
      |> result.unwrap(dict.new())
      |> dict.to_list
      |> list.map(fn(entry) { #(platform.path_key(entry.0), entry.1) })
      |> dict.from_list
    Error(_) -> dict.new()
  }
}

pub fn video_page_url(rating_key: String) -> Option(String) {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> jellyfin.video_page_url(rating_key)
    Ok(media_server.Plex) -> plex_video_page_url(rating_key)
    Error(_) -> None
  }
}

fn plex_video_page_url(rating_key: String) -> Option(String) {
  case envoy.get("PLEX_MACHINE_ID") {
    Ok(machine) if machine != "" -> {
      let base =
        envoy.get("PLEX_URL") |> result.unwrap("http://127.0.0.1:32400")
      let base = case string.ends_with(base, "/") {
        True -> string.drop_end(base, 1)
        False -> base
      }
      Some(
        base
        <> "/web/index.html#!/server/"
        <> machine
        <> "/details?key=%2Flibrary%2Fmetadata%2F"
        <> rating_key,
      )
    }
    _ -> None
  }
}

fn index_path() -> String {
  let root = envoy.get("DATA_DIR") |> result.unwrap("./data")
  let name = case media_server.from_env() {
    Ok(media_server.Plex) -> "plex-index.json"
    Ok(media_server.Jellyfin) -> "jellyfin-index.json"
    Error(_) -> "disabled-index.json"
  }
  root <> "/cache/" <> name
}

fn cache_video_keys(videos: List(EpisodeRow)) -> Nil {
  let root = envoy.get("DATA_DIR") |> result.unwrap("./data")
  let directory = root <> "/cache"
  let path = index_path()
  let temporary = path <> ".tmp." <> int.to_string(unique_integer([Positive]))
  let content =
    videos
    |> list.map(fn(video) {
      #(platform.path_key(video.1), json.string(video.0))
    })
    |> json.object
    |> json.to_string
  case simplifile.create_directory_all(directory) {
    Error(_) -> Nil
    Ok(_) -> {
      case simplifile.write(temporary, content) {
        Ok(_) -> {
          let _ = simplifile.rename(temporary, path)
          Nil
        }
        Error(_) -> Nil
      }
    }
  }
}

fn enrich_video_titles(library_dir: String, videos: List(EpisodeRow)) -> Nil {
  case media_server.from_env() {
    Ok(media_server.Plex) -> enrich_plex_video_titles(library_dir, videos)
    _ -> Nil
  }
}

fn enrich_plex_video_titles(
  library_dir: String,
  videos: List(EpisodeRow),
) -> Nil {
  let prefix = platform.path_key(library_dir)
  let prefix = case string.ends_with(prefix, "/") {
    True -> prefix
    False -> prefix <> "/"
  }
  let cache_dir =
    platform.join(platform.dirname(library_dir), "cache/video-metadata")
  list.each(videos, fn(video) {
    let #(rating_key, path, title, summary, date) = video
    // Plex serves other libraries too. Only enrich media below this managed root.
    case string.starts_with(platform.path_key(path), prefix) {
      False -> Nil
      True ->
        case media_info.read(path, cache_dir) {
          None -> Nil
          Some(metadata) ->
            case episode_updates(metadata, title, summary, date) {
              [] -> Nil
              fields -> plex_update_metadata(rating_key, fields)
            }
        }
    }
  })
}

pub fn episode_updates(
  metadata: media_info.Metadata,
  title: String,
  summary: String,
  date: String,
) -> List(#(String, String)) {
  [
    #("title", metadata.title, title),
    #("summary", metadata.description, summary),
    #("originallyAvailableAt", plex_date(metadata.upload_date), date),
  ]
  |> list.filter_map(fn(field) {
    case field.1 {
      Some(value) -> {
        let value = string.trim(value)
        case value != "" && value != string.trim(field.2) {
          True -> Ok(#(field.0, value))
          False -> Error(Nil)
        }
      }
      None -> Error(Nil)
    }
  })
}

fn plex_date(upload_date: Option(String)) -> Option(String) {
  use raw <- option.then(upload_date)
  let date = case string.length(raw) {
    8 ->
      string.slice(raw, 0, 4)
      <> "-"
      <> string.slice(raw, 4, 2)
      <> "-"
      <> string.slice(raw, 6, 2)
    _ -> raw
  }
  case timestamp.parse_rfc3339(date <> "T00:00:00Z") {
    Ok(_) -> Some(date)
    Error(_) -> None
  }
}

/// ytdl-sub names sidecars after the media filename stem, so
/// `episode.mp4` has `episode.info.json` beside it.
pub fn info_sidecar_path(media_path: String) -> String {
  case
    list.find(
      [
        ".mp4",
        ".mkv",
        ".webm",
        ".mov",
        ".mp3",
        ".m4a",
        ".opus",
        ".flac",
        ".wav",
      ],
      fn(extension) { string.ends_with(media_path, extension) },
    )
  {
    Ok(extension) ->
      string.drop_end(media_path, string.length(extension)) <> ".info.json"
    Error(_) -> media_path <> ".info.json"
  }
}

/// Parse a Plex media-container XML response into item key, file path, and
/// current title rows. Kept public so Plex's XML contract can be tested
/// without making a request to a running server.
pub fn parse_videos_xml(xml: String) -> List(#(String, String, String)) {
  plex_parse_videos(xml)
}

/// Parse a section-list XML document for one section key. The result contains
/// its type, scan state and configured locations, or an error on ambiguity.
pub fn parse_managed_section_xml(
  xml: String,
  section_id: String,
) -> Result(#(String, Bool, List(String)), String) {
  plex_parse_managed_section(xml, section_id)
}

/// Parse all media file paths in a Plex section response. Every Video must
/// include a Part file path for the response to be considered complete.
pub fn parse_section_paths_xml(xml: String) -> Result(List(String), String) {
  plex_parse_section_paths(xml)
}

/// Read a strict section snapshot for guarded trash cleanup.
pub fn managed_section_inventory_result() -> Result(
  #(String, Bool, List(String), List(String)),
  String,
) {
  case media_server.from_env() {
    Ok(media_server.Plex) -> plex_managed_section_inventory_result()
    Ok(media_server.Jellyfin) ->
      Error("Plex trash cleanup is disabled for Jellyfin")
    Error(message) -> Error(message)
  }
}

/// Return watched file paths, None when Plex cleanup is not configured, and an
/// error when a configured Plex server cannot be reached or parsed.
pub fn watched_video_paths_result() -> Result(Option(List(String)), String) {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> jellyfin.watched_video_paths_result()
    Ok(media_server.Plex) -> plex_watched_video_paths_result()
    Error(message) -> Error(message)
  }
}

fn plex_watched_video_paths_result() -> Result(Option(List(String)), String) {
  case plex_watched_videos_result() {
    Ok(#(False, _)) -> Ok(None)
    Ok(#(True, #(watched, active))) ->
      Ok(Some(exclude_active_paths(watched, active)))
    Error(message) -> Error(message)
  }
}

/// Return every file Plex must protect from low-space cleanup: active session
/// parts and partially watched episode parts. None means Plex is unconfigured.
pub fn cleanup_protected_paths_result() -> Result(Option(List(String)), String) {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> jellyfin.cleanup_protected_paths_result()
    Ok(media_server.Plex) -> legacy_cleanup_protected_paths_result()
    Error(message) -> Error(message)
  }
}

fn legacy_cleanup_protected_paths_result() -> Result(
  Option(List(String)),
  String,
) {
  case plex_cleanup_protected_paths_result() {
    Ok(#(False, _)) -> Ok(None)
    Ok(#(True, paths)) -> Ok(Some(paths))
    Error(message) -> Error(message)
  }
}

/// Keep media being watched in Plex out of any cleanup candidate set.
pub fn exclude_active_paths(
  watched: List(String),
  active: List(String),
) -> List(String) {
  let protected =
    active
    |> list.map(fn(path) { #(platform.path_key(path), True) })
    |> dict.from_list
  list.filter(watched, fn(path) {
    !dict.has_key(protected, platform.path_key(path))
  })
}

fn integration_configured() -> Bool {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      case jellyfin.config_from_env() {
        Ok(None) -> False
        _ -> True
      }
    Ok(media_server.Plex) ->
      case envoy.get("PLEX_SECTION_ID") {
        Ok(section) -> string.trim(section) != ""
        Error(_) -> False
      }
    Error(_) -> True
  }
}

fn current_library_videos_result() -> Result(List(EpisodeRow), String) {
  case media_server.from_env() {
    Ok(media_server.Plex) -> plex_library_videos_result()
    Ok(media_server.Jellyfin) ->
      jellyfin.library_videos_result()
      |> result.map(list.map(_, fn(row) { #(row.0, row.1, row.2, "", "") }))
    Error(message) -> Error(message)
  }
}

fn current_refresh_library_result(cooldown_ms: Int) -> Result(Nil, String) {
  case media_server.from_env() {
    Ok(media_server.Plex) -> plex_refresh_library_result(cooldown_ms)
    Ok(media_server.Jellyfin) -> jellyfin.refresh_library_result(cooldown_ms)
    Error(message) -> Error(message)
  }
}

/// Parse the file paths for Plex items with a positive viewCount.
pub fn parse_watched_paths_xml(xml: String) -> List(String) {
  plex_parse_watched_paths(xml)
}

/// Parse all active Plex session part paths. Invalid/non-container XML returns
/// an error so watched cleanup can fail closed instead of deleting a rewatched file.
pub fn parse_active_paths_xml(xml: String) -> Result(List(String), String) {
  plex_parse_active_paths(xml)
}

/// Parse all Part paths for episodes with viewOffset > 0 and viewCount = 0.
/// Invalid or incomplete section XML fails closed.
pub fn parse_partial_watched_paths_xml(
  xml: String,
) -> Result(List(String), String) {
  plex_parse_partial_watched_paths(xml)
}

@external(erlang, "plex_ffi", "refresh_library_result")
fn plex_refresh_library_result(cooldown_ms: Int) -> Result(Nil, String)

@external(erlang, "plex_ffi", "library_episode_fields_result")
fn plex_library_videos_result() -> Result(List(EpisodeRow), String)

@external(erlang, "plex_ffi", "managed_section_inventory_result")
fn plex_managed_section_inventory_result() -> Result(
  #(String, Bool, List(String), List(String)),
  String,
)

@external(erlang, "plex_ffi", "watched_videos_result")
fn plex_watched_videos_result() -> Result(
  #(Bool, #(List(String), List(String))),
  String,
)

@external(erlang, "plex_ffi", "cleanup_protected_paths_result")
fn plex_cleanup_protected_paths_result() -> Result(
  #(Bool, List(String)),
  String,
)

@external(erlang, "plex_ffi", "update_metadata")
fn plex_update_metadata(
  rating_key: String,
  fields: List(#(String, String)),
) -> Nil

@external(erlang, "plex_ffi", "parse_videos")
fn plex_parse_videos(xml: String) -> List(#(String, String, String))

@external(erlang, "plex_ffi", "parse_managed_section")
fn plex_parse_managed_section(
  xml: String,
  section_id: String,
) -> Result(#(String, Bool, List(String)), String)

@external(erlang, "plex_ffi", "parse_section_paths")
fn plex_parse_section_paths(xml: String) -> Result(List(String), String)

@external(erlang, "plex_ffi", "parse_watched_paths")
fn plex_parse_watched_paths(xml: String) -> List(String)

@external(erlang, "plex_ffi", "parse_active_paths")
fn plex_parse_active_paths(xml: String) -> Result(List(String), String)

@external(erlang, "plex_ffi", "parse_partial_watched_paths")
fn plex_parse_partial_watched_paths(xml: String) -> Result(List(String), String)

type UniqueOption {
  Positive
}

@external(erlang, "erlang", "unique_integer")
fn unique_integer(options: List(UniqueOption)) -> Int

@external(erlang, "plex_ffi", "active_files")
pub fn active_files() -> Result(List(String), String)

@external(erlang, "plex_ffi", "episode_files")
pub fn episode_files() -> Result(List(#(String, List(String))), String)

@external(erlang, "plex_ffi", "delete_episode")
pub fn delete_unavailable_episode(
  key: String,
  verified_paths: List(String),
) -> Result(Nil, String)
