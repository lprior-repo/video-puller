/// Durable, global record of completed YouTube IDs.
///
/// The flat archive is compatible with yt-dlp's `--download-archive` format.
/// ytdl-sub's own per-show mapping archives are preserved separately and are
/// imported during refresh so prior downloads remain known across relabels.
import engine/media_info
import engine/playback_history
import engine/subscription_window
import envoy
import gleam/dict
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set
import gleam/string
import infra/platform
import simplifile

/// Record a successfully completed YouTube video before its media is removed.
/// Repeated calls are safe and durable across process or machine restarts.
pub fn remember(data_root: String, video_id: String) -> Result(Nil, String) {
  case valid_id(video_id) {
    False -> Error("invalid YouTube video ID")
    True -> remember_ffi(data_root, video_id)
  }
}

/// Merge completed media and ytdl-sub mapping archives into the durable ledger.
/// Partially downloaded files are ignored; ytdl-sub mappings only contain
/// entries finalized by the download transaction.
pub fn refresh(data_root: String) -> Result(Int, String) {
  refresh_with_window(data_root, None)
  |> result.map(fn(history) { list.length(history.0) })
}

fn refresh_with_window(
  data_root: String,
  bounds: Option(#(Int, Int)),
) -> Result(#(List(String), set.Set(String)), String) {
  use _ <- result.try(ensure_cache(data_root))
  use lines <- result.try(read_archive_ffi(data_root))
  use known <- result.try(parse_ids(lines))
  let #(library, retired_library) = library_roots(data_root)
  use live <- result.try(walk_mappings(library, 0, bounds))
  use retired <- result.try(walk_mappings(retired_library, 0, None))
  let media = completed_media_ids(library, data_root)
  let all_ids =
    list.unique(
      list.flatten([
        known,
        list.map(live, pair_id),
        list.map(retired, pair_id),
        media,
      ]),
    )
  use _ <- result.try(remember_many(data_root, all_ids))
  case bounds {
    None -> Ok(#(all_ids, set.new()))
    Some(_) -> {
      let recoverable =
        live
        |> list.filter_map(fn(entry) {
          case entry {
            #(id, True) -> Ok(id)
            #(_, False) -> Error(Nil)
          }
        })
        |> set.from_list
      let protected =
        live
        |> list.filter_map(fn(entry) {
          case entry {
            #(id, False) -> Ok(id)
            #(_, True) -> Error(Nil)
          }
        })
        |> list.append(list.map(retired, pair_id))
        |> list.append(media)
        |> list.append(completed_media_ids(retired_library, data_root))
        |> set.from_list
      Ok(#(all_ids, set.difference(recoverable, protected)))
    }
  }
}

fn pair_id(entry: #(String, Bool)) -> String {
  entry.0
}

/// Return the current archive path for ytdl-sub's per-job snapshot option.
pub fn archive_path(data_root: String) -> String {
  data_root <> "/ytdl-sub/download-history/archive.txt"
}

/// Write a fresh private yt-dlp archive snapshot for one ytdl-sub job.
/// ytdl-sub rolls back the configured archive after each URL, so this path is
/// never the shared ledger itself.
pub fn write_snapshot(
  data_root: String,
  snapshot_path: String,
) -> Result(Nil, String) {
  use _ <- result.try(refresh(data_root))
  use entries <- result.try(read_archive_ffi(data_root))
  write_job_archive(snapshot_path, entries)
}

/// Permit recovery of known missing episodes in the rolling window. Only the
/// job's temporary archive is filtered, so the permanent history is retained.
pub fn write_window_snapshot(
  data_root: String,
  snapshot_path: String,
  bounds: #(Int, Int),
) -> Result(Nil, String) {
  use #(_, recoverable) <- result.try(refresh_with_window(
    data_root,
    Some(bounds),
  ))
  use known <- result.try(known_ids(data_root))
  use watched <- result.try(playback_history.completed_set(data_root))
  let recoverable = set.difference(recoverable, watched)
  let contents =
    known
    |> list.filter(fn(id) { !set.contains(recoverable, id) })
    |> list.map(fn(id) { "youtube " <> id <> "\n" })
    |> string.concat
  write_job_archive(snapshot_path, contents)
}

fn write_job_archive(path: String, contents: String) -> Result(Nil, String) {
  use _ <- result.try(ensure_parent(path))
  // An interrupted ytdl-sub job may leave a private backup it would restore
  // over the freshly generated snapshot the next time this channel runs.
  use _ <- result.try(clear_job_backup_ffi(path <> ".backup"))
  simplifile.write(path, contents)
  |> result.map_error(fn(_) { "cannot write download archive snapshot" })
}

/// Read the known YouTube IDs from the shared ledger.
pub fn known_ids(data_root: String) -> Result(List(String), String) {
  read_archive_ffi(data_root)
  |> result.try(parse_ids)
}

/// Check whether a value can safely enter yt-dlp's archive as a YouTube ID.
pub fn is_youtube_id(value: String) -> Bool {
  valid_id(value)
}

fn remember_many(data_root: String, ids: List(String)) -> Result(Nil, String) {
  let ids = list.filter(ids, valid_id)
  remember_many_ffi(data_root, ids)
}

fn parse_ids(contents: String) -> Result(List(String), String) {
  let lines = string.split(contents, "\n")
  case list.all(lines, valid_archive_line) {
    False -> Error("download history archive contains an invalid entry")
    True ->
      Ok(
        lines
        |> list.filter_map(fn(line) {
          case string.split(string.trim(line), " ") {
            ["youtube", id] -> Ok(id)
            _ -> Error(Nil)
          }
        })
        |> list.unique,
      )
  }
}

fn valid_archive_line(line: String) -> Bool {
  let trimmed = string.trim(line)
  case string.is_empty(trimmed) || string.starts_with(trimmed, "#") {
    True -> True
    False ->
      case string.split(trimmed, " ") {
        ["youtube", id] -> valid_id(id)
        _ -> False
      }
  }
}

fn walk_mappings(
  directory: String,
  depth: Int,
  bounds: Option(#(Int, Int)),
) -> Result(List(#(String, Bool)), String) {
  case depth > 8 || not_real_directory(directory) {
    True -> Ok([])
    False ->
      case simplifile.read_directory(directory) {
        Error(_) -> Error("cannot scan ytdl-sub download archives")
        Ok(entries) ->
          list.try_map(entries, fn(name) {
            let path = directory <> "/" <> name
            case
              string.starts_with(name, ".ytdl-sub-")
              && string.ends_with(name, "-download-archive.json")
            {
              True ->
                case real_file(path) {
                  True -> read_mapping(path, directory, bounds)
                  False -> Ok([])
                }
              False ->
                case real_directory(path) {
                  True -> walk_mappings(path, depth + 1, bounds)
                  False -> Ok([])
                }
            }
          })
          |> result.map(list.flatten)
      }
  }
}

type Mapping {
  Mapping(
    extractor: String,
    upload_date: Option(String),
    file_names: List(String),
  )
}

fn read_mapping(
  path: String,
  directory: String,
  bounds: Option(#(Int, Int)),
) -> Result(List(#(String, Bool)), String) {
  use contents <- result.try(
    simplifile.read(path)
    |> result.map_error(fn(_) {
      "cannot read ytdl-sub download archive " <> path
    }),
  )
  use entries <- result.try(
    json.parse(contents, decode.dict(decode.string, mapping_decoder()))
    |> result.map_error(fn(_) {
      "cannot parse ytdl-sub download archive " <> path
    }),
  )
  dict.to_list(entries)
  |> list.filter_map(fn(entry) {
    let #(id, mapping) = entry
    case string.lowercase(mapping.extractor) == "youtube" && valid_id(id) {
      False -> Error(Nil)
      True -> {
        let recoverable = case bounds {
          Some(window) ->
            subscription_window.includes(window, mapping.upload_date)
            && !list.any(mapping.file_names, media_info.is_archived_short)
            && missing_media(directory, mapping.file_names)
          None -> False
        }
        Ok(#(id, recoverable))
      }
    }
  })
  |> Ok
}

fn mapping_decoder() -> decode.Decoder(Mapping) {
  use extractor <- decode.field("extractor", decode.string)
  use upload_date <- decode.optional_field(
    "upload_date",
    None,
    decode.one_of(decode.optional(decode.string), [decode.success(None)]),
  )
  use file_names <- decode.optional_field(
    "file_names",
    [],
    decode.one_of(decode.list(decode.string), [decode.success([])]),
  )
  decode.success(Mapping(extractor, upload_date, file_names))
}

fn missing_media(directory: String, file_names: List(String)) -> Bool {
  case list.filter(file_names, is_media_file) {
    [] -> False
    paths -> list.all(paths, fn(path) { missing_episode(directory, path) })
  }
}

fn missing_episode(directory: String, path: String) -> Bool {
  case string.split(path, "/") {
    [season, name] if name != "" && name != "." && name != ".." ->
      string.starts_with(season, "Season ")
      && simplifile.is_symlink(directory <> "/" <> season) == Ok(False)
      && simplifile.is_symlink(directory <> "/" <> path) == Ok(False)
      && simplifile.file_info(directory <> "/" <> path)
      == Error(simplifile.Enoent)
    _ -> False
  }
}

fn completed_media_ids(library_dir: String, data_root: String) -> List(String) {
  walk_media(library_dir, 0)
  |> list.filter_map(fn(path) {
    case media_info.read(path, data_root <> "/cache/video-metadata") {
      Some(metadata) ->
        case metadata.id {
          Some(id) ->
            case valid_id(id) {
              True -> Ok(id)
              False -> Error(Nil)
            }
          _ -> Error(Nil)
        }
      None -> Error(Nil)
    }
  })
  |> list.unique
}

fn library_roots(data_root: String) -> #(String, String) {
  let library = case envoy.get("LIBRARY_DIR") {
    Ok(path) if path != "" -> platform.absolute_path(path)
    _ -> data_root <> "/library"
  }
  #(library, platform.join(platform.dirname(library), "retired-library"))
}

fn walk_media(directory: String, depth: Int) -> List(String) {
  case depth > 8 || not_real_directory(directory) {
    True -> []
    False ->
      case simplifile.read_directory(directory) {
        Error(_) -> []
        Ok(entries) ->
          entries
          |> list.flat_map(fn(name) {
            let path = directory <> "/" <> name
            case not_real_directory(path) {
              True ->
                case is_media_file(name) && real_file(path) {
                  True -> [path]
                  False -> []
                }
              False -> walk_media(path, depth + 1)
            }
          })
      }
  }
}

fn is_media_file(name: String) -> Bool {
  list.any(
    [".mp4", ".mkv", ".webm", ".mov", ".mp3", ".m4a", ".opus", ".flac", ".wav"],
    fn(extension) { string.ends_with(name, extension) },
  )
}

fn valid_id(value: String) -> Bool {
  let allowed =
    string.to_graphemes(
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-",
    )
  let characters = string.to_graphemes(value)
  list.length(characters) == 11
  && list.all(characters, fn(character) { list.contains(allowed, character) })
}

fn ensure_cache(data_root: String) -> Result(Nil, String) {
  simplifile.create_directory_all(data_root <> "/ytdl-sub/download-history")
  |> result.map_error(fn(_) { "cannot create download history directory" })
}

fn ensure_parent(path: String) -> Result(Nil, String) {
  simplifile.create_directory_all(platform.dirname(path))
  |> result.map_error(fn(_) { "cannot create archive snapshot directory" })
}

fn not_real_directory(path: String) -> Bool {
  case simplifile.is_symlink(path), simplifile.is_directory(path) {
    Ok(False), Ok(True) -> False
    _, _ -> True
  }
}

fn real_directory(path: String) -> Bool {
  case simplifile.is_symlink(path), simplifile.is_directory(path) {
    Ok(False), Ok(True) -> True
    _, _ -> False
  }
}

fn real_file(path: String) -> Bool {
  case simplifile.is_symlink(path), simplifile.is_file(path) {
    Ok(False), Ok(True) -> True
    _, _ -> False
  }
}

@external(erlang, "download_history_ffi", "remember")
fn remember_ffi(data_root: String, video_id: String) -> Result(Nil, String)

@external(erlang, "download_history_ffi", "read_archive")
fn read_archive_ffi(data_root: String) -> Result(String, String)

@external(erlang, "download_history_ffi", "remember_many")
fn remember_many_ffi(
  data_root: String,
  ids: List(String),
) -> Result(Nil, String)

@external(erlang, "download_history_ffi", "clear_job_backup")
fn clear_job_backup_ffi(path: String) -> Result(Nil, String)
