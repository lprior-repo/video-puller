/// Bound app-owned diagnostics and completed rollout directories.
import deployment/auto_redeploy
import deployment/checks
import envoy
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import simplifile
import tooling/system

const retention = 1_209_600

const log_limit = 25_165_824

const retained_log = 2_097_152

pub fn run(
  installation: checks.Installation,
  now: Int,
) -> Result(json.Json, String) {
  let deployments = installation.app <> "/deployments"
  use lock <- result.try(system.acquire_lock(deployments <> "/.lock"))
  system.protect(
    fn() {
      use _ <- result.try(sync_updater(installation))
      use _ <- result.try(prune_deployments(deployments, now))
      use _ <- result.try(prune_auxiliary(
        installation.app <> "/maintenance",
        "shipment.",
        2,
        now,
      ))
      use _ <- result.try(prune_auxiliary(
        installation.app <> "/maintenance/outbound",
        "video-puller-state-",
        3,
        now,
      ))
      let logs = [
        installation.app <> "/data/logs/video-puller.log",
        deployments <> "/updater.log",
        deployments <> "/updater-error.log",
      ]
      let state = checks.wait_health(installation, 3000)
      case state {
        Ok(checks.Health(_, _, _, downloads)) if downloads != "running" -> {
          use _ <- result.try(
            list.try_each(logs, fn(path) {
              rotate(path, log_limit, retained_log)
            }),
          )
          Ok(json.object([#("housekeeping", json.string("checked"))]))
        }
        _ ->
          Ok(
            json.object([
              #("housekeeping", json.string("log rotation deferred until idle")),
            ]),
          )
      }
    },
    fn() { system.release_lock(lock) },
  )
}

fn sync_updater(installation: checks.Installation) -> Result(Nil, String) {
  let home = envoy.get("HOME") |> result.unwrap("")
  let agent = home <> "/Library/LaunchAgents/local.video-puller.updater.plist"
  case
    checks.checkpoint_supported(installation)
    && simplifile.is_file(agent) == Ok(True)
    && simplifile.is_symlink(agent) == Ok(False)
  {
    False -> Ok(Nil)
    True -> {
      let module_path = "/video_puller/ebin/deployment@auto_redeploy.beam"
      use shipped <- result.try(system.sha256(
        installation.app <> "/build/erlang-shipment" <> module_path,
      ))
      let current =
        system.sha256(
          installation.app <> "/bin/updater-shipment" <> module_path,
        )
      case current == Ok(shipped) {
        True -> Ok(Nil)
        False ->
          auto_redeploy.install(installation) |> result.map(fn(_) { Nil })
      }
    }
  }
}

pub fn prune_deployments(root: String, now: Int) -> Result(Nil, String) {
  let owned =
    simplifile.read_directory(root)
    |> result.unwrap([])
    |> list.filter_map(fn(name) {
      let path = root <> "/" <> name
      case
        safe_bundle(name),
        simplifile.is_symlink(path),
        simplifile.file_info(path)
      {
        True, Ok(False), Ok(info) ->
          case simplifile.read(path <> "/result.json") {
            Ok(receipt) ->
              case json.parse(receipt, release_decoder()) {
                Ok(commit) ->
                  case
                    string.ends_with(name, "-" <> string.slice(commit, 0, 8))
                  {
                    True -> Ok(#(path, info.mtime_seconds))
                    False -> Error(Nil)
                  }
                _ -> Error(Nil)
              }
            _ -> Error(Nil)
          }
        _, _, _ -> Error(Nil)
      }
    })
  owned
  |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
  |> list.drop(2)
  |> list.filter(fn(row) { now - row.1 >= retention })
  |> list.try_each(fn(row) { system.remove_tree(row.0) })
}

fn release_decoder() -> decode.Decoder(String) {
  decode.one_of(decode.at(["result", "commit"], decode.string), [
    decode.at(["commit"], decode.string),
  ])
}

fn safe_bundle(name: String) -> Bool {
  case string.split(name, "-") {
    [prefix, revision] ->
      string.length(prefix) == 24
      && string.length(revision) == 8
      && list.all(string.to_graphemes(prefix <> revision), fn(char) {
        string.contains("0123456789abcdef", char)
      })
    _ -> False
  }
}

fn prune_auxiliary(
  root: String,
  prefix: String,
  keep: Int,
  now: Int,
) -> Result(Nil, String) {
  let entries =
    simplifile.read_directory(root)
    |> result.unwrap([])
    |> list.filter_map(fn(name) {
      let path = root <> "/" <> name
      case owned_auxiliary(path, name, prefix), simplifile.file_info(path) {
        True, Ok(info) -> Ok(#(path, info.mtime_seconds))
        _, _ -> Error(Nil)
      }
    })
  entries
  |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
  |> list.drop(keep)
  |> list.filter(fn(pair) { now - pair.1 >= retention })
  |> list.try_each(fn(pair) { system.remove_tree(pair.0) })
}

fn owned_auxiliary(path: String, name: String, prefix: String) -> Bool {
  string.starts_with(name, prefix)
  && simplifile.is_symlink(path) == Ok(False)
  && case prefix {
    "shipment." ->
      string.length(name) == 17
      && simplifile.is_file(path <> "/entrypoint.sh") == Ok(True)
    _ ->
      string.length(name) == 40
      && string.ends_with(name, ".tar.gz.gpg")
      && simplifile.is_file(path) == Ok(True)
  }
}

@external(erlang, "maintenance_ffi", "rotate")
pub fn rotate(path: String, limit: Int, retained: Int) -> Result(Nil, String)
