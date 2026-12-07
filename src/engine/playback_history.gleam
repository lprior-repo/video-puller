/// A durable completion record survives media and Plex metadata removal.
/// The file name is the verified YouTube ID and the contents are Unix seconds.
import gleam/int
import gleam/list
import gleam/result
import gleam/set
import gleam/string
import simplifile
import tooling/system

fn directory(root: String) -> String {
  root <> "/ytdl-sub/playback-history"
}

pub fn record(root: String, id: String, timestamp: Int) -> Result(Nil, String) {
  use _ <- result.try(case valid_id(id) {
    True -> Ok(Nil)
    False -> Error("Invalid YouTube ID in playback evidence")
  })
  let dir = directory(root)
  use _ <- result.try(system.private_directory(dir))
  let path = dir <> "/" <> id
  case simplifile.is_file(path) {
    Ok(True) -> Ok(Nil)
    _ -> system.atomic_write(path, int.to_string(timestamp))
  }
}

pub fn count_since(root: String, cutoff: Int) -> Result(Int, String) {
  use names <- result.try(completed_ids(root))
  names
  |> list.try_map(fn(id) {
    simplifile.read(directory(root) <> "/" <> id)
    |> result.replace_error("Cannot read playback completion")
    |> result.try(fn(contents) {
      int.parse(string.trim(contents))
      |> result.replace_error("Invalid playback completion timestamp")
    })
  })
  |> result.map(fn(timestamps) {
    list.count(timestamps, fn(timestamp) { timestamp >= cutoff })
  })
}

pub fn completed_ids(root: String) -> Result(List(String), String) {
  case simplifile.read_directory(directory(root)) {
    Ok(names) -> Ok(list.filter(names, fn(name) { string.length(name) == 11 }))
    Error(simplifile.Enoent) -> Ok([])
    Error(_) -> Error("Cannot list playback history")
  }
}

pub fn completed_set(root: String) -> Result(set.Set(String), String) {
  completed_ids(root) |> result.map(set.from_list)
}

fn valid_id(id: String) -> Bool {
  string.length(id) == 11
  && list.all(string.to_graphemes(id), fn(char) {
    string.contains(
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-",
      char,
    )
  })
}
