/// Read lightweight Shorts IDs first so ytdl-sub only resolves metadata for
/// the next batch of videos. The download snapshot remains authoritative.
import engine/download_history
import engine/shell
import envoy
import gleam/int
import gleam/list
import gleam/result
import gleam/set
import gleam/string
import simplifile

pub type Entry {
  Entry(id: String, index: Int)
}

pub fn fetch(
  url: String,
  skip_restricted: Bool,
  timeout: Int,
) -> Result(List(Entry), String) {
  let cookies = case envoy.get("YOUTUBE_COOKIE_FILE") {
    Ok(path) if path != "" -> ["--cookies", path]
    _ -> []
  }
  let args =
    list.append(
      [
        "--flat-playlist",
        "--quiet",
        "--no-warnings",
        "--no-ignore-errors",
        "--print",
        "%(id)s|%(availability)s|%(playlist_index)s",
      ],
      list.append(cookies, [url]),
    )
  use response <- result.try(
    shell.run_with_timeout("yt-dlp", args, timeout)
    |> result.replace_error("Shorts catalog request timed out"),
  )
  case
    response.exit_code,
    string.contains(response.stdout, "This channel does not have a shorts tab")
  {
    0, _ -> parse(response.stdout, skip_restricted)
    _, True -> Ok([])
    _, False ->
      Error("Shorts catalog request failed: " <> string.trim(response.stdout))
  }
}

pub fn parse(
  contents: String,
  skip_restricted: Bool,
) -> Result(List(Entry), String) {
  contents
  |> string.split("\n")
  |> list.filter(fn(line) { string.trim(line) != "" })
  |> list.try_map(fn(line) {
    case string.split(string.trim(line), "|") {
      [id, availability, index] -> {
        use index <- result.try(
          int.parse(index)
          |> result.replace_error("Invalid Shorts catalog position"),
        )
        case index > 0 && download_history.is_youtube_id(id) {
          False -> Error("Invalid Shorts catalog entry")
          True -> Ok(#(Entry(id, index), availability))
        }
      }
      _ -> Error("Unexpected output in Shorts catalog")
    }
  })
  |> result.map(fn(rows) {
    rows
    |> list.filter(fn(row) {
      !list.contains(["private", "needs_auth"], row.1)
      && !{
        skip_restricted
        && list.contains(["premium_only", "subscriber_only"], row.1)
      }
    })
    |> list.map(fn(row) { row.0 })
  })
}

pub fn missing(
  entries: List(Entry),
  snapshot: String,
) -> Result(List(Entry), String) {
  use contents <- result.try(
    simplifile.read(snapshot)
    |> result.replace_error("Cannot read Shorts download snapshot"),
  )
  let known =
    contents
    |> string.split("\n")
    |> list.filter_map(fn(line) {
      case string.split(string.trim(line), " ") {
        ["youtube", id] -> Ok(id)
        _ -> Error(Nil)
      }
    })
    |> set.from_list
  Ok(list.filter(entries, fn(entry) { !set.contains(known, entry.id) }))
}

pub fn write_batch(
  subscriptions: String,
  entries: List(Entry),
  maximum: Int,
) -> Result(String, String) {
  use source <- result.try(
    simplifile.read(subscriptions)
    |> result.replace_error("Cannot read Shorts subscription"),
  )
  let positions =
    list.take(entries, maximum)
    |> list.map(fn(entry) { int.to_string(entry.index) })
    |> string.join(",")
  use _ <- result.try(
    case positions != "" && string.contains(source, "  ytdl_options:\n") {
      True -> Ok(Nil)
      False -> Error("Cannot bound Shorts download batch")
    },
  )
  let batch = subscriptions <> ".batch.yaml"
  let config =
    string.replace(
      source,
      "  ytdl_options:\n",
      "  ytdl_options:\n    playlist_items: \"" <> positions <> "\"\n",
    )
  use _ <- result.try(
    simplifile.write(batch, config)
    |> result.replace_error("Cannot prepare Shorts download batch"),
  )
  Ok(batch)
}
