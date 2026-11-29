/// Optional Jellyfin integration. Credentials never leave the local instance.
/// Every cleanup snapshot must contain the entire configured library and valid
/// selected-user playback data. A failed request or parse never permits deletion.
import envoy
import gleam/dict
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import gleam/uri
import infra/platform
import simplifile

pub type Config {
  Config(base_url: String, api_key: String, library_id: String, user_id: String)
}

pub type Item {
  Item(
    id: String,
    title: String,
    paths: List(String),
    played: Bool,
    position_ticks: Int,
  )
}

pub type Page {
  Page(items: List(Item), total: Int, start: Int)
}

pub type ActiveItem {
  ActiveItem(id: String, paths: List(String))
}

type Library {
  Library(id: String, kind: String, locations: List(String))
}

const page_size = 500

const max_items = 100_000

pub fn config_from_env() -> Result(Option(Config), String) {
  use key <- result.try(api_key_from_env())
  parse_config(
    env("JELLYFIN_URL"),
    key,
    env("JELLYFIN_LIBRARY_ID"),
    env("JELLYFIN_USER_ID"),
  )
}

fn api_key_from_env() -> Result(String, String) {
  case
    string.trim(env("JELLYFIN_API_KEY_FILE")),
    string.trim(env("JELLYFIN_API_KEY"))
  {
    "", key -> Ok(key)
    path, "" ->
      case simplifile.read(path) {
        Ok(value) ->
          case string.trim(value) {
            "" -> Error("JELLYFIN_API_KEY_FILE is empty")
            key -> Ok(key)
          }
        Error(_) -> Error("cannot read JELLYFIN_API_KEY_FILE")
      }
    _, _ ->
      Error(
        "configure either JELLYFIN_API_KEY_FILE or JELLYFIN_API_KEY, not both",
      )
  }
}

/// An empty API configuration is an intentional file-only integration.
/// A partially supplied configuration is an error, never a disabled cleanup.
pub fn parse_config(
  url: String,
  api_key: String,
  library_id: String,
  user_id: String,
) -> Result(Option(Config), String) {
  let key = string.trim(api_key)
  let library = string.trim(library_id)
  let user = string.trim(user_id)
  case key, library, user {
    "", "", "" -> Ok(None)
    "", _, _ | _, "", _ | _, _, "" ->
      Error(
        "Jellyfin API integration requires JELLYFIN_API_KEY, JELLYFIN_LIBRARY_ID and JELLYFIN_USER_ID",
      )
    _, _, _ -> {
      let base = case string.trim(url) {
        "" -> "http://127.0.0.1:8096"
        value -> drop_trailing_slashes(value)
      }
      case
        valid_base_url(base)
        && safe_id(library)
        && safe_id(user)
        && valid_key(key)
      {
        True -> Ok(Some(Config(base, key, library, user)))
        False ->
          Error("invalid Jellyfin URL, credential, library ID or user ID")
      }
    }
  }
}

pub fn configured() -> Bool {
  case config_from_env() {
    Ok(Some(_)) -> True
    _ -> False
  }
}

pub fn library_videos_result() -> Result(
  List(#(String, String, String)),
  String,
) {
  use config <- result.try(required_config())
  use items <- result.try(inventory(config))
  Ok(
    list.flat_map(items, fn(item) {
      list.map(item.paths, fn(path) { #(item.id, path, item.title) })
    }),
  )
}

pub fn watched_video_paths_result() -> Result(Option(List(String)), String) {
  use configured <- result.try(config_from_env())
  case configured, delete_watched_enabled() {
    None, _ | _, False -> Ok(None)
    Some(config), True -> {
      use #(items, active) <- result.try(playback_snapshot(config))
      use protected <- result.try(protected_paths(items, active))
      let protected =
        protected
        |> list.map(fn(path) { #(platform.path_key(path), True) })
        |> dict.from_list
      Ok(Some(
        items
        |> list.filter(fn(item) { item.played && item.position_ticks == 0 })
        |> list.flat_map(fn(item) { item.paths })
        |> list.filter(fn(path) {
          !dict.has_key(protected, platform.path_key(path))
        })
        |> list.unique,
      ))
    }
  }
}

/// Linking a media server never implicitly enables watched-video deletion.
pub fn delete_watched_enabled() -> Bool {
  string.lowercase(string.trim(env("JELLYFIN_DELETE_WATCHED"))) == "true"
}

pub fn cleanup_protected_paths_result() -> Result(Option(List(String)), String) {
  use configured <- result.try(config_from_env())
  case configured {
    None -> Ok(None)
    Some(config) -> {
      use #(items, active) <- result.try(playback_snapshot(config))
      use paths <- result.try(protected_paths(items, active))
      Ok(Some(paths))
    }
  }
}

/// Refresh only the configured library. Never ask Jellyfin to delete media.
pub fn refresh_library_result(cooldown_ms: Int) -> Result(Nil, String) {
  use configured <- result.try(config_from_env())
  case configured {
    None -> Ok(Nil)
    Some(config) -> {
      use allowed <- result.try(reserve_refresh(
        config.base_url,
        config.library_id,
        cooldown_ms,
      ))
      case allowed {
        False -> Ok(Nil)
        True ->
          request(
            config,
            "POST",
            "/Items/"
              <> config.library_id
              <> "/Refresh?Recursive=true&MetadataRefreshMode=Default&ImageRefreshMode=Default&ReplaceAllMetadata=false&ReplaceAllImages=false",
          )
          |> result.map(fn(_) { Nil })
      }
    }
  }
}

pub fn video_page_url(id: String) -> Option(String) {
  case config_from_env(), safe_id(id) {
    Ok(Some(config)), True ->
      Some(config.base_url <> "/web/index.html#!/details?id=" <> id)
    _, _ -> None
  }
}

/// The file-only integration can open Jellyfin without storing an API key.
pub fn web_url(raw_url: String) -> Option(String) {
  let base = case string.trim(raw_url) {
    "" -> "http://127.0.0.1:8096"
    value -> drop_trailing_slashes(value)
  }
  case valid_base_url(base) {
    True -> Some(base <> "/web/index.html")
    False -> None
  }
}

fn playback_snapshot(
  config: Config,
) -> Result(#(List(Item), List(ActiveItem)), String) {
  use libraries <- result.try(request(config, "GET", "/Library/VirtualFolders"))
  use _ <- result.try(validate_library_json(
    libraries,
    config.library_id,
    managed_library_root(),
  ))
  use items <- result.try(inventory(config))
  use body <- result.try(request(config, "GET", "/Sessions"))
  use active <- result.try(parse_sessions_json(body))
  Ok(#(items, active))
}

/// Destructive cleanup is limited to the dedicated library at our actual
/// managed path. A complete response for the wrong library is not sufficient.
pub fn validate_library_json(
  body: String,
  library_id: String,
  managed_root: String,
) -> Result(Nil, String) {
  use libraries <- result.try(
    json.parse(body, decode.list(library_decoder()))
    |> result.map_error(fn(_) {
      "invalid Jellyfin library configuration response"
    }),
  )
  case list.filter(libraries, fn(library) { library.id == library_id }) {
    [Library(_, "tvshows", [location])] ->
      case
        platform.path_key(drop_trailing_slashes(location))
        == platform.path_key(drop_trailing_slashes(managed_root))
      {
        True -> Ok(Nil)
        False ->
          Error(
            "Jellyfin cleanup requires a dedicated library containing only LIBRARY_DIR",
          )
      }
    _ -> Error("Jellyfin cleanup requires one dedicated TV Shows library")
  }
}

fn library_decoder() -> decode.Decoder(Library) {
  use id <- decode.field("ItemId", decode.string)
  use kind <- decode.optional_field(
    "CollectionType",
    None,
    decode.optional(decode.string),
  )
  use locations <- decode.field("Locations", decode.list(decode.string))
  decode.success(Library(
    id,
    option.unwrap(kind, ""),
    list.map(locations, platform.normalize_path),
  ))
}

fn managed_library_root() -> String {
  case string.trim(env("LIBRARY_DIR")) {
    "" -> {
      let data = case string.trim(env("DATA_DIR")) {
        "" -> "./data"
        path -> path
      }
      platform.join(platform.absolute_path(data), "library")
    }
    path -> platform.absolute_path(path)
  }
}

fn inventory(config: Config) -> Result(List(Item), String) {
  collect_items(fn(start) {
    request(
      config,
      "GET",
      "/Items?ParentId="
        <> config.library_id
        <> "&UserId="
        <> config.user_id
        <> "&Recursive=true&IncludeItemTypes=Episode&Fields=Path,MediaSources&EnableUserData=true&EnableTotalRecordCount=true&SortBy=SortName&SortOrder=Ascending&Limit="
        <> int.to_string(page_size)
        <> "&StartIndex="
        <> int.to_string(start),
    )
  })
}

/// Collect a bounded, complete inventory; changing totals, repeated IDs, short
/// responses and missing user-data fields fail closed before cleanup starts.
pub fn collect_items(
  fetch: fn(Int) -> Result(String, String),
) -> Result(List(Item), String) {
  collect_pages(fetch, 0, None, [], dict.new())
}

fn collect_pages(
  fetch: fn(Int) -> Result(String, String),
  start: Int,
  expected_total: Option(Int),
  pages: List(List(Item)),
  ids: dict.Dict(String, Bool),
) -> Result(List(Item), String) {
  use body <- result.try(fetch(start))
  use page <- result.try(parse_page_json(body))
  let count = list.length(page.items)
  let total_matches = case expected_total {
    None -> True
    Some(total) -> total == page.total
  }
  let current_ids = list.map(page.items, fn(item) { item.id })
  let unique =
    list.length(list.unique(current_ids)) == count
    && list.all(current_ids, fn(id) { !dict.has_key(ids, id) })
  case
    page.start == start
    && total_matches
    && unique
    && count <= page_size
    && start + count <= page.total
    && page.total <= max_items
  {
    False -> Error("incomplete or inconsistent Jellyfin library inventory")
    True -> {
      let pages = [page.items, ..pages]
      case start + count == page.total, count == page_size {
        True, _ -> Ok(pages |> list.reverse |> list.flatten)
        False, False -> Error("truncated Jellyfin library inventory")
        False, True -> {
          let ids =
            list.fold(current_ids, ids, fn(found, id) {
              dict.insert(found, id, True)
            })
          collect_pages(fetch, start + count, Some(page.total), pages, ids)
        }
      }
    }
  }
}

pub fn parse_page_json(body: String) -> Result(Page, String) {
  json.parse(body, page_decoder())
  |> result.map_error(fn(_) { "invalid Jellyfin library or playback metadata" })
}

fn page_decoder() -> decode.Decoder(Page) {
  use items <- decode.field("Items", decode.list(item_decoder()))
  use total <- decode.field("TotalRecordCount", decode.int)
  use start <- decode.field("StartIndex", decode.int)
  let page = Page(items, total, start)
  case total >= 0 && start >= 0 {
    True -> decode.success(page)
    False -> decode.failure(page, "nonnegative Jellyfin pagination")
  }
}

fn item_decoder() -> decode.Decoder(Item) {
  use id <- decode.field("Id", decode.string)
  use title <- decode.field("Name", decode.string)
  use kind <- decode.field("Type", decode.string)
  use path <- decode.field("Path", decode.string)
  use sources <- decode.optional_field(
    "MediaSources",
    [],
    decode.list(source_path_decoder()),
  )
  use played <- decode.then(decode.at(["UserData", "Played"], decode.bool))
  use position <- decode.then(decode.at(
    ["UserData", "PlaybackPositionTicks"],
    decode.int,
  ))
  let paths =
    list.map([path, ..sources], platform.normalize_path) |> list.unique
  let item = Item(id, title, paths, played, position)
  case
    safe_id(id)
    && kind == "Episode"
    && title != ""
    && position >= 0
    && list.all(paths, valid_media_path)
  {
    True -> decode.success(item)
    False -> decode.failure(item, "complete local Jellyfin episode")
  }
}

fn source_path_decoder() -> decode.Decoder(String) {
  use path <- decode.field("Path", decode.string)
  decode.success(path)
}

pub fn parse_sessions_json(body: String) -> Result(List(ActiveItem), String) {
  json.parse(body, decode.list(session_decoder()))
  |> result.map(fn(sessions) {
    list.filter_map(sessions, fn(session) {
      case session {
        Some(item) -> Ok(item)
        None -> Error(Nil)
      }
    })
  })
  |> result.map_error(fn(_) { "invalid Jellyfin active playback response" })
}

fn session_decoder() -> decode.Decoder(Option(ActiveItem)) {
  use playing <- decode.optional_field(
    "NowPlayingItem",
    None,
    decode.optional(active_item_decoder()),
  )
  decode.success(playing)
}

fn active_item_decoder() -> decode.Decoder(ActiveItem) {
  use id <- decode.field("Id", decode.string)
  use path <- decode.optional_field(
    "Path",
    None,
    decode.optional(decode.string),
  )
  use sources <- decode.optional_field(
    "MediaSources",
    [],
    decode.list(source_path_decoder()),
  )
  let paths = case path {
    None -> sources
    Some(path) -> [path, ..sources]
  }
  let paths = list.map(paths, platform.normalize_path) |> list.unique
  let active = ActiveItem(id, paths)
  case safe_id(id) && list.all(paths, valid_media_path) {
    True -> decode.success(active)
    False -> decode.failure(active, "valid active Jellyfin item")
  }
}

/// Protect partial playback even when the item has already been marked played.
/// A session with no path must resolve to a complete inventory item by its ID.
pub fn protected_paths(
  items: List(Item),
  active: List(ActiveItem),
) -> Result(List(String), String) {
  let index =
    items |> list.map(fn(item) { #(item.id, item.paths) }) |> dict.from_list
  use active_paths <- result.try(
    list.try_map(active, fn(session) {
      case dict.get(index, session.id), session.paths {
        Ok(paths), extra -> Ok(list.append(paths, extra))
        Error(_), _ ->
          Error(
            "cannot resolve a Jellyfin active playback path; cleanup paused",
          )
      }
    }),
  )
  let partial =
    items
    |> list.filter(fn(item) { item.position_ticks > 0 })
    |> list.flat_map(fn(item) { item.paths })
  Ok(list.append(partial, list.flatten(active_paths)) |> list.unique)
}

fn valid_media_path(path: String) -> Bool {
  let absolute =
    string.starts_with(path, "/")
    || case string.split(path, ":/") {
      [drive, tail] -> string.length(drive) == 1 && tail != ""
      _ -> False
    }
  absolute
  && !string.contains(path, "\u{0}")
  && !string.contains(path, "/../")
  && !string.ends_with(path, "/..")
  && !string.contains(path, "/./")
}

fn safe_id(value: String) -> Bool {
  value != ""
  && string.length(value) <= 128
  && list.all(string.to_graphemes(value), fn(char) {
    string.length(char) == 1
    && string.contains(
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_",
      char,
    )
  })
}

fn valid_key(value: String) -> Bool {
  !string.contains(value, "\r")
  && !string.contains(value, "\n")
  && !string.contains(value, "\u{0}")
}

fn valid_base_url(value: String) -> Bool {
  case uri.parse(value) {
    Ok(parsed) ->
      { parsed.scheme == Some("http") || parsed.scheme == Some("https") }
      && parsed.host != None
      && parsed.host != Some("")
      && parsed.userinfo == None
      && parsed.query == None
      && parsed.fragment == None
      && !string.contains(value, "\r")
      && !string.contains(value, "\n")
    Error(_) -> False
  }
}

fn drop_trailing_slashes(value: String) -> String {
  case string.ends_with(value, "/") {
    True -> drop_trailing_slashes(string.drop_end(value, 1))
    False -> value
  }
}

fn env(name: String) -> String {
  envoy.get(name) |> result.unwrap("")
}

fn required_config() -> Result(Config, String) {
  use config <- result.try(config_from_env())
  case config {
    Some(config) -> Ok(config)
    None -> Error("Jellyfin API integration is not configured")
  }
}

fn request(
  config: Config,
  method: String,
  path: String,
) -> Result(String, String) {
  http_request(config.base_url, config.api_key, method, path)
}

@external(erlang, "jellyfin_ffi", "request")
fn http_request(
  base_url: String,
  api_key: String,
  method: String,
  path: String,
) -> Result(String, String)

@external(erlang, "jellyfin_ffi", "reserve_refresh")
fn reserve_refresh(
  base_url: String,
  library_id: String,
  cooldown_ms: Int,
) -> Result(Bool, String)
