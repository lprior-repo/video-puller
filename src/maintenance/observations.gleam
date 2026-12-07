import deployment/checks
import engine/subscription_progress
import engine/ytdl_sub
import gleam/bit_array
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/set
import gleam/string
import gleam/time/timestamp
import infra/platform
import maintenance/incidents.{type Problem, Problem}
import simplifile
import tooling/system

const hour = 3600

pub fn detect(installation: checks.Installation, now: Int) -> List(Problem) {
  let root = checks.env(installation, "DATA_DIR", "")
  let health = health_problems(installation, root, now)
  let storage = storage_problems(installation, now)
  let backup = backup_problems(installation, now)
  let release = release_problems(installation, now)
  let plex = plex_problems(installation, now)
  let offsite = case
    simplifile.file_info(
      installation.app <> "/maintenance/offsite-receipt.json",
    )
  {
    Ok(info) ->
      when(
        now - info.mtime_seconds > 48 * hour,
        "offsite-backup",
        "Video Puller hasn't verified an offsite backup in the last 48 hours.",
        now,
        hour,
      )
    Error(_) -> []
  }
  list.flatten([health, storage, backup, release, plex, offsite])
}

fn health_problems(
  installation: checks.Installation,
  root: String,
  now: Int,
) -> List(Problem) {
  let port = checks.env(installation, "PORT", "8080")
  let decoder = {
    use state <- decode.field("status", decode.string)
    use db <- decode.field("database", decode.string)
    use enabled <- decode.field("auto_download_enabled", decode.bool)
    use session <- decode.field("youtube_session", decode.string)
    use download <- decode.field("downloads", download_decoder())
    decode.success(#(state, db, enabled, session, download))
  }
  let health = {
    use response <- result.try(system.request(
      "http://127.0.0.1:" <> port <> "/health",
      [],
      4000,
    ))
    use text <- result.try(
      bit_array.to_string(response.body)
      |> result.replace_error("unreadable health"),
    )
    json.parse(text, decoder) |> result.replace_error("unreadable health")
  }
  case health {
    Ok(#("ok", "connected", True, session, #(state, success, failures))) -> {
      let stale = case success {
        Some(last) if last > 0 -> now - last >= 24 * hour
        _ -> failures >= 3
      }
      let stagnant = state == "running" && poll_progress_is_stale(root, now)
      when(
        session == "stale"
          || session == "expired"
          || session == "needs_browser_access",
        "youtube-sign-in",
        "The YouTube session needs attention.",
        now,
        hour,
      )
      |> list.append(when(
        stale || stagnant,
        "download-stalled",
        "Video Puller has gone too long without a successful scan or active download progress.",
        now,
        hour,
      ))
    }
    Ok(#("ok", "connected", False, _, _)) -> []
    _ -> [
      Problem(
        "app-unavailable",
        "Video Puller is unavailable on the Mac.",
        now,
        1800,
      ),
    ]
  }
}

fn download_decoder() -> decode.Decoder(#(String, option.Option(Int), Int)) {
  use state <- decode.field("state", decode.string)
  use last <- decode.optional_field(
    "last_success_at",
    None,
    decode.optional(decode.int),
  )
  use failures <- decode.optional_field("consecutive_failures", 0, decode.int)
  decode.success(#(state, last, failures))
}

fn poll_progress_is_stale(root: String, now: Int) -> Bool {
  let running =
    subscription_progress.read_snapshots(root)
    |> list.filter(fn(row) { row.status == "running" })
  running != []
  && list.all(running, fn(row) { now - row.updated_at / 1000 >= 2 * hour })
}

fn storage_problems(
  installation: checks.Installation,
  now: Int,
) -> List(Problem) {
  let external = case checks.verify_storage(installation) {
    Ok(_) -> []
    Error(message) -> [Problem("media-drive", message, now, 1800)]
  }
  let internal = case
    system.checked("df", ["-Pk", "/System/Volumes/Data"], "", 5000)
  {
    Error(_) -> []
    Ok(output) -> {
      let free = {
        use line <- result.try(list.last(string.split(output, "\n")))
        string.split(line, " ")
        |> list.filter(fn(field) { field != "" })
        |> list.drop(3)
        |> list.first
        |> result.try(int.parse)
      }
      case free {
        Ok(kib) if kib < 15 * 1024 * 1024 -> [
          Problem(
            "mac-disk",
            "The Mac has less than 15 GiB free on its internal drive.",
            now,
            1800,
          ),
        ]
        _ -> []
      }
    }
  }
  list.append(external, internal)
}

fn backup_problems(
  installation: checks.Installation,
  now: Int,
) -> List(Problem) {
  let root =
    checks.env(
      installation,
      "STATE_BACKUP_DIR",
      installation.app <> "/state-backups",
    )
  let latest =
    simplifile.read_directory(root)
    |> result.unwrap([])
    |> list.filter_map(fn(name) {
      let path = platform.join(root, name)
      case
        simplifile.read(path <> "/.state-backup-marker"),
        simplifile.file_info(path <> "/database.sqlite")
      {
        Ok(marker), Ok(info) if marker == "complete\n" -> Ok(info.mtime_seconds)
        _, _ -> Error(Nil)
      }
    })
    |> list.fold(0, int.max)
  when(
    now - latest > 48 * hour,
    "backup-stale",
    "The app has no recent completed state backup.",
    now,
    hour,
  )
}

fn plex_problems(installation: checks.Installation, now: Int) -> List(Problem) {
  case checks.verify_plex(installation) {
    Ok(_) -> plex_indexing_problems(installation, now)
    Error(_) -> [
      Problem(
        "plex-playback",
        "Plex could not stream a sample from the managed YouTube library.",
        now,
        1800,
      ),
    ]
  }
}

fn plex_indexing_problems(
  installation: checks.Installation,
  now: Int,
) -> List(Problem) {
  let library = checks.env(installation, "DATA_DIR", "") <> "/library"
  case checks.plex_indexed_paths(installation) {
    Error(_) -> []
    Ok(indexed) -> {
      let known = indexed |> list.map(platform.path_key) |> set.from_list
      let missing =
        ytdl_sub.list_library_media(library)
        |> list.count(fn(path) {
          !set.contains(known, platform.path_key(path))
          && case simplifile.file_info(path) {
            Ok(info) -> now - info.mtime_seconds >= hour
            Error(_) -> False
          }
        })
      when(
        missing > 0,
        "plex-indexing",
        int.to_string(missing)
          <> " saved videos have been waiting at least an hour for Plex indexing.",
        now,
        1800,
      )
    }
  }
}

fn release_problems(
  installation: checks.Installation,
  now: Int,
) -> List(Problem) {
  let installed = {
    use body <- result.try(
      simplifile.read(installation.app <> "/RELEASE.json")
      |> result.replace_error(""),
    )
    json.parse(body, decode.at(["commit"], decode.string))
    |> result.replace_error("")
  }
  let actions =
    system.checked(
      "gh",
      [
        "api",
        "repos/lprior-repo/video-puller/actions/workflows/test.yml/runs?branch=main&event=push&per_page=1",
      ],
      "",
      8000,
    )
  let decoder = {
    use commit <- decode.field("head_sha", decode.string)
    use run <- decode.field("id", decode.int)
    use created <- decode.field("created_at", decode.string)
    use status <- decode.field("status", decode.string)
    use conclusion <- decode.optional_field(
      "conclusion",
      None,
      decode.optional(decode.string),
    )
    decode.success(#(commit, run, created, status, conclusion))
  }
  case installed, actions {
    Ok(installed), Ok(body) ->
      case
        json.parse(body, decode.at(["workflow_runs"], decode.list(decoder)))
      {
        Ok([#(commit, run, created, status, conclusion), ..])
          if commit != installed
        -> {
          let since = case timestamp.parse_rfc3339(created) {
            Ok(value) -> timestamp.to_unix_seconds_and_nanoseconds(value).0
            Error(_) -> now
          }
          let link =
            " https://github.com/lprior-repo/video-puller/actions/runs/"
            <> int.to_string(run)
          case status, conclusion {
            "completed", Some("success") ->
              when(
                now - since >= 12 * hour,
                "update-deferred-" <> commit,
                "A tested Video Puller update has been waiting to install for over 12 hours."
                  <> link,
                since,
                12 * hour,
              )
            _, _ ->
              when(
                now - since >= 1800,
                "update-check",
                "The Video Puller update has been waiting on its required GitHub check for over 30 minutes."
                  <> link,
                since,
                1800,
              )
          }
        }
        _ -> []
      }
    _, _ -> []
  }
}

fn when(
  yes: Bool,
  key: String,
  message: String,
  since: Int,
  delay: Int,
) -> List(Problem) {
  case yes {
    True -> [Problem(key, message, since, delay)]
    False -> []
  }
}
