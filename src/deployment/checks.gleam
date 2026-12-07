import deployment/plist
import envoy
import gleam/bit_array
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import infra/platform
import infra/plex
import simplifile
import tooling/system.{Element, Text}

pub type Installation {
  Installation(
    agent: String,
    app: String,
    env: Dict(String, String),
    target: String,
  )
}

pub type Health {
  Health(state: String, database: String, scheduler: String, downloads: String)
}

pub type Workflow {
  Workflow(
    id: Int,
    commit: String,
    branch: String,
    event: String,
    path: String,
    status: String,
    conclusion: String,
    url: String,
  )
}

pub fn checkpoint_supported(installation: Installation) -> Bool {
  case simplifile.read(installation.app <> "/RELEASE.json") {
    Ok(manifest) ->
      json.parse(manifest, decode.at(["checkpoint_drain"], decode.bool))
      |> result.unwrap(False)
    Error(_) -> False
  }
}

pub fn env(
  installation: Installation,
  key: String,
  fallback: String,
) -> String {
  dict.get(installation.env, key) |> result.unwrap(fallback)
}

pub fn read_plist(path: String) -> Result(json.Json, String) {
  case simplifile.read(path) {
    Ok(contents) ->
      case plist.decode(contents) {
        Ok(value) -> Ok(value)
        Error(_) -> convert_plist(path)
      }
    Error(_) -> convert_plist(path)
  }
}

fn convert_plist(path: String) -> Result(json.Json, String) {
  use xml <- result.try(system.checked(
    "plutil",
    ["-convert", "xml1", "-o", "-", path],
    "",
    5000,
  ))
  plist.decode(xml)
}

pub fn read_installation(path: String) -> Result(Installation, String) {
  use path <- result.try(system.canonical_path(path))
  use owner <- result.try(system.owner_uid(path))
  case owner == system.current_uid() {
    False -> Error("LaunchAgent must belong to the current user")
    True -> {
      use contents <- result.try(read_plist(path))
      decode_installation(path, json.to_string(contents), system.current_uid())
    }
  }
}

pub fn decode_installation(
  path: String,
  contents: String,
  uid: Int,
) -> Result(Installation, String) {
  let decoder = {
    use label <- decode.field("Label", decode.string)
    use app <- decode.field("WorkingDirectory", decode.string)
    use keep_alive <- decode.field("KeepAlive", decode.bool)
    use arguments <- decode.field(
      "ProgramArguments",
      decode.list(decode.string),
    )
    use environment <- decode.field(
      "EnvironmentVariables",
      decode.dict(decode.string, decode.string),
    )
    decode.success(#(label, app, keep_alive, arguments, environment))
  }
  use values <- result.try(
    json.parse(contents, decoder)
    |> result.replace_error("Invalid LaunchAgent configuration"),
  )
  let #(label, configured_app, keep_alive, arguments, environment) = values
  use app <- result.try(system.canonical_path(configured_app))
  let executable_suffix = "/build/erlang-shipment/entrypoint.sh"
  case
    label == "local.video-puller"
    && {
      arguments == [configured_app <> executable_suffix, "run"]
      || arguments == [app <> executable_suffix, "run"]
    }
  {
    False -> Error("Unexpected LaunchAgent executable; installation unchanged")
    True ->
      case keep_alive {
        False -> Error("KeepAlive must remain enabled")
        True ->
          Ok(Installation(
            path,
            app,
            environment,
            "gui/" <> int.to_string(uid) <> "/" <> label,
          ))
      }
  }
}

pub fn workflow_decoder() -> decode.Decoder(Workflow) {
  use id <- decode.field("id", decode.int)
  use commit <- decode.field("head_sha", decode.string)
  use branch <- decode.field("head_branch", decode.string)
  use event <- decode.field("event", decode.string)
  use path <- decode.field("path", decode.string)
  use status <- decode.field("status", decode.string)
  use conclusion <- decode.field("conclusion", decode.optional(decode.string))
  use url <- decode.field("html_url", decode.string)
  decode.success(Workflow(
    id,
    commit,
    branch,
    event,
    path,
    status,
    case conclusion {
      Some(value) -> value
      None -> ""
    },
    url,
  ))
}

pub fn accepted_ci(
  runs: List(Workflow),
  commit: String,
) -> Result(String, String) {
  let eligible =
    runs
    |> list.filter(fn(run) {
      run.commit == commit
      && run.branch == "main"
      && run.event == "push"
      && run.path == ".github/workflows/test.yml"
    })
    |> list.sort(fn(a, b) { int.compare(b.id, a.id) })
  case eligible {
    [run, ..] if run.status == "completed" && run.conclusion == "success" ->
      Ok(run.url)
    _ -> Error("The exact main commit has not passed GitHub CI")
  }
}

pub fn require_ci(source: String, commit: String) -> Result(String, String) {
  use output <- result.try(system.checked(
    "gh",
    [
      "api",
      "repos/lprior-repo/video-puller/actions/runs?head_sha="
        <> commit
        <> "&per_page=30",
    ],
    source,
    30_000,
  ))
  use runs <- result.try(
    json.parse(
      output,
      decode.at(["workflow_runs"], decode.list(workflow_decoder())),
    )
    |> result.replace_error("Cannot read CI result"),
  )
  accepted_ci(runs, commit)
}

pub fn health_decoder() -> decode.Decoder(Health) {
  use status <- decode.field("status", decode.string)
  use database <- decode.field("database", decode.string)
  use scheduler <- decode.field("scheduler", decode.string)
  use downloads <- decode.optional_field("downloads", "", {
    use state <- decode.field("state", decode.string)
    decode.success(state)
  })
  decode.success(Health(status, database, scheduler, downloads))
}

pub fn healthy(value: Health) -> Bool {
  value.state == "ok"
  && value.database == "connected"
  && value.scheduler == "responsive"
}

pub fn wait_health(
  installation: Installation,
  timeout: Int,
) -> Result(Health, String) {
  wait_health_until(installation, system.monotonic_ms() + timeout)
}

fn wait_health_until(
  installation: Installation,
  deadline: Int,
) -> Result(Health, String) {
  case system.monotonic_ms() >= deadline {
    True -> Error("Deployed database/scheduler health check failed")
    False -> {
      let response = {
        use response <- result.try(system.request(
          "http://127.0.0.1:" <> env(installation, "PORT", "8080") <> "/health",
          [],
          2000,
        ))
        use _ <- result.try(case response.status {
          200 -> Ok(Nil)
          _ -> Error("Unhealthy HTTP response")
        })
        use contents <- result.try(
          bit_array.to_string(response.body)
          |> result.replace_error("Invalid health response"),
        )
        json.parse(contents, health_decoder())
        |> result.replace_error("Invalid health response")
      }
      case response {
        Ok(value)
          if value.state == "ok"
          && value.database == "connected"
          && value.scheduler == "responsive"
        -> Ok(value)
        _ -> {
          system.sleep(500)
          wait_health_until(installation, deadline)
        }
      }
    }
  }
}

pub fn verify_storage(installation: Installation) -> Result(Nil, String) {
  let data = env(installation, "DATA_DIR", "")
  let is_directory = simplifile.is_directory(data) |> result.unwrap(False)
  case platform.is_absolute(data) && is_directory {
    False -> Error("Configured data volume is unavailable")
    True -> {
      use _ <- result.try(verify_volume(installation))
      use output <- result.try(system.checked("df", ["-Pk", data], "", 5000))
      let free =
        output
        |> string.split("\n")
        |> list.last
        |> result.try(fn(line) {
          line
          |> string.split(" ")
          |> list.filter(fn(s) { s != "" })
          |> list.drop(3)
          |> list.first
          |> result.try(int.parse)
        })
      let minimum =
        env(installation, "MIN_FREE_GB", "50")
        |> int.parse
        |> result.unwrap(50)
        |> int.max(1)
      case free {
        Ok(kib) if kib >= minimum * 1024 * 1024 -> Ok(Nil)
        _ -> Error("External volume is below its free-space reserve")
      }
    }
  }
}

fn verify_volume(installation: Installation) -> Result(Nil, String) {
  case env(installation, "STORAGE_VOLUME", "") {
    "" -> Ok(Nil)
    volume -> {
      use output <- result.try(system.checked(
        "diskutil",
        ["info", "-plist", volume],
        "",
        5000,
      ))
      use properties <- result.try(plist.decode(output))
      let decoder = {
        use mount <- decode.field("MountPoint", decode.string)
        use uuid <- decode.field("VolumeUUID", decode.string)
        decode.success(#(mount, uuid))
      }
      case json.parse(json.to_string(properties), decoder) {
        Ok(#(mount, uuid)) if mount == volume ->
          case uuid == env(installation, "STORAGE_VOLUME_UUID", "") {
            True -> Ok(Nil)
            False ->
              Error("External volume identity changed; installation unchanged")
          }
        _ -> Error("External volume identity changed; installation unchanged")
      }
    }
  }
}

pub fn verify_plex(installation: Installation) -> Result(json.Json, String) {
  case
    env(installation, "PLEX_URL", ""),
    env(installation, "PLEX_SECTION_ID", "")
  {
    "", _ | _, "" -> Ok(json.object([#("configured", json.bool(False))]))
    base, section -> {
      use token <- result.try(plex_token(installation))
      let headers = [#("X-Plex-Token", token)]
      let base = trim_slash(base)
      use identity <- result.try(fetch_xml(base <> "/identity", headers))
      use listing <- result.try(fetch_xml(
        base <> "/library/sections/" <> section <> "/all?type=4",
        list.append(headers, [
          #("X-Plex-Container-Start", "0"),
          #("X-Plex-Container-Size", "1"),
        ]),
      ))
      case find_element(listing, "Part") {
        None ->
          Ok(
            json.object([
              #("configured", json.bool(True)),
              #("reachable", json.bool(True)),
              #("stream_test", json.string("empty_library")),
            ]),
          )
        Some(part) -> {
          use path <- result.try(attribute(part, "file"))
          use key <- result.try(attribute(part, "key"))
          use path <- result.try(system.canonical_path(path))
          use library <- result.try(system.canonical_path(
            env(installation, "DATA_DIR", "") <> "/library",
          ))
          case
            string.starts_with(path, library <> "/")
            && string.starts_with(key, "/")
            && !string.starts_with(key, "//")
          {
            False -> Error("Plex sample is outside the managed library")
            True -> {
              use response <- result.try(system.request(
                base <> key,
                list.append(headers, [#("Range", "bytes=0-65535")]),
                15_000,
              ))
              use expected <- result.try(read_prefix(path, 65_536))
              case
                response.status == 206
                && bit_array.byte_size(response.body) > 0
                && response.body == expected
              {
                False -> Error("Plex streaming verification failed")
                True ->
                  Ok(
                    json.object([
                      #("configured", json.bool(True)),
                      #("reachable", json.bool(True)),
                      #(
                        "server_version",
                        json.string(
                          attribute(identity, "version") |> result.unwrap(""),
                        ),
                      ),
                      #("range_http_status", json.int(206)),
                      #(
                        "range_bytes",
                        json.int(bit_array.byte_size(response.body)),
                      ),
                      #("matches_media", json.bool(True)),
                    ]),
                  )
              }
            }
          }
        }
      }
    }
  }
}

pub fn plex_indexed_paths(
  installation: Installation,
) -> Result(List(String), String) {
  use token <- result.try(plex_token(installation))
  let section = env(installation, "PLEX_SECTION_ID", "")
  let base = trim_slash(env(installation, "PLEX_URL", ""))
  case base != "" && int.parse(section) != Error(Nil) {
    False -> Error("Invalid managed Plex section")
    True -> {
      let listing =
        base
        <> "/library/sections/"
        <> section
        <> "/all?type=4&X-Plex-Container-Start=0&X-Plex-Container-Size=100000"
      use response <- result.try(system.request(
        listing,
        [#("X-Plex-Token", token)],
        12_000,
      ))
      case response.status {
        200 ->
          bit_array.to_string(response.body)
          |> result.replace_error("Unreadable Plex inventory")
          |> result.try(plex.parse_section_paths_xml)
        _ -> Error("Plex inventory request failed")
      }
    }
  }
}

fn plex_token(installation: Installation) -> Result(String, String) {
  case env(installation, "PLEX_TOKEN", "") {
    "" -> {
      use home <- result.try(
        envoy.get("HOME")
        |> result.replace_error("Home directory is unavailable"),
      )
      use properties <- result.try(read_plist(
        home <> "/Library/Preferences/com.plexapp.plexmediaserver.plist",
      ))
      json.parse(
        json.to_string(properties),
        decode.at(["PlexOnlineToken"], decode.string),
      )
      |> result.replace_error(
        "Plex verification requires the existing local Plex session",
      )
    }
    token -> Ok(token)
  }
}

fn fetch_xml(
  url: String,
  headers: List(#(String, String)),
) -> Result(system.Xml, String) {
  use response <- result.try(system.request(url, headers, 15_000))
  case response.status >= 200 && response.status < 300 {
    False -> Error("Plex server request failed")
    True -> {
      use contents <- result.try(
        bit_array.to_string(response.body)
        |> result.replace_error("Invalid Plex response"),
      )
      system.parse_xml(contents)
    }
  }
}

pub fn attribute(node: system.Xml, name: String) -> Result(String, String) {
  case node {
    Element(_, attributes, _) ->
      list.key_find(attributes, name)
      |> result.replace_error("Missing XML attribute")
    Text(_) -> Error("Missing XML attribute")
  }
}

fn find_element(node: system.Xml, name: String) -> Option(system.Xml) {
  case node {
    Element(kind, _, _) if kind == name -> Some(node)
    Element(_, _, children) ->
      children
      |> list.find_map(fn(child) {
        case find_element(child, name) {
          Some(value) -> Ok(value)
          None -> Error(Nil)
        }
      })
      |> fn(value) {
        case value {
          Ok(value) -> Some(value)
          Error(_) -> None
        }
      }
    Text(_) -> None
  }
}

fn trim_slash(value: String) -> String {
  case string.ends_with(value, "/") {
    True -> trim_slash(string.drop_end(value, 1))
    False -> value
  }
}

@external(erlang, "tooling_system_ffi", "read_prefix")
fn read_prefix(path: String, length: Int) -> Result(BitArray, String)
