/// On-demand checks and portable backups independent of the running service.
import deployment/checks
import envoy
import gleam/io
import gleam/json
import gleam/list
import gleam/result
import gleam/time/timestamp
import maintenance/backup
import maintenance/housekeeping
import maintenance/incidents
import maintenance/observations
import maintenance/readiness
import simplifile
import tooling/system

pub fn main() -> Nil {
  case execute(system.arguments()) {
    Ok(output) -> io.println(json.to_string(output))
    Error(message) -> {
      io.println("Video Puller maintenance failed: " <> message)
      system.halt(1)
    }
  }
}

fn execute(arguments: List(String)) -> Result(json.Json, String) {
  use home <- result.try(
    envoy.get("HOME") |> result.replace_error("Home directory unavailable"),
  )
  use installation <- result.try(checks.read_installation(
    home <> "/Library/LaunchAgents/local.video-puller.plist",
  ))
  let directory = installation.app <> "/maintenance"
  use _ <- result.try(case simplifile.is_symlink(directory) {
    Ok(False) | Error(simplifile.Enoent) -> system.private_directory(directory)
    _ -> Error("Unsafe maintenance state directory")
  })
  use lock <- result.try(system.acquire_lock(directory <> "/.lock"))
  system.protect(
    fn() {
      let state = directory <> "/incidents.json"
      case arguments {
        ["check"] -> check(installation, state)
        ["ack", ..ids] -> {
          use previous <- result.try(incidents.read(state))
          use _ <- result.try(incidents.save(
            state,
            incidents.delivered(previous, ids),
          ))
          Ok(json.object([#("acknowledged", json.array(ids, json.string))]))
        }
        ["backup"] -> backup.build(installation)
        ["readiness"] -> readiness.check(installation)
        ["offsite-status"] -> backup.offsite_status(installation)
        ["offsite-ack", checksum] ->
          backup.acknowledge_offsite(installation, checksum)
        ["housekeeping"] ->
          housekeeping.run(
            installation,
            timestamp.to_unix_seconds_and_nanoseconds(timestamp.system_time()).0,
          )
        ["restore-check", file] -> {
          use _ <- result.try(backup.verify(installation, file))
          Ok(json.object([#("restore_verified", json.bool(True))]))
        }
        _ ->
          Error(
            "Use check, ack, backup, restore-check, readiness, or housekeeping",
          )
      }
    },
    fn() { system.release_lock(lock) },
  )
}

fn check(
  installation: checks.Installation,
  state: String,
) -> Result(json.Json, String) {
  let now = timestamp.to_unix_seconds_and_nanoseconds(timestamp.system_time()).0
  let observed = observations.detect(installation, now)
  use previous <- result.try(incidents.read(state))
  let current = incidents.advance(previous, observed, now)
  use _ <- result.try(incidents.save(state, current))
  let pending = incidents.pending(current, observed, now)
  Ok(
    json.object([
      #("pending", json.array(pending, incidents.render)),
      #("observed_count", json.int(list.length(current))),
    ]),
  )
}
