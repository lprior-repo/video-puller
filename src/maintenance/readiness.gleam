/// Non-disruptive first-login checks for the configured Mac.
import deployment/checks.{type Installation}
import gleam/int
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import tooling/system

pub fn check(installation: Installation) -> Result(json.Json, String) {
  let domain = "gui/" <> int.to_string(system.current_uid()) <> "/"
  let jobs = [
    "local.video-puller",
    "local.video-puller.updater",
    "local.video-puller.watchdog",
  ]
  let loaded =
    list.map(jobs, fn(label) {
      let active =
        system.checked("launchctl", ["print", domain <> label], "", 5000)
      json.object([
        #("job", json.string(label)),
        #("loaded", json.bool(result.is_ok(active))),
      ])
    })
  let filevault =
    system.checked("fdesetup", ["status"], "", 5000)
    |> result.unwrap("FileVault status unavailable.")
  let settings =
    system.checked("pmset", ["-g", "custom"], "", 5000)
    |> result.unwrap("")
  let automatic_restart =
    settings
    |> string.split("\n")
    |> list.any(fn(line) {
      let words =
        line
        |> string.trim
        |> string.split(" ")
        |> list.filter(fn(word) { word != "" })
      words == ["autorestart", "1"]
    })
  let storage = checks.verify_storage(installation)
  let health = checks.wait_health(installation, 3000)
  let plex = checks.verify_plex(installation)
  Ok(
    json.object([
      #("launch_agents", json.array(loaded, fn(value) { value })),
      #("filevault", json.string(filevault)),
      #("automatic_restart", json.bool(automatic_restart)),
      #("verified_external_storage", json.bool(result.is_ok(storage))),
      #("app_healthy", json.bool(result.is_ok(health))),
      #("plex_playback", json.bool(result.is_ok(plex))),
    ]),
  )
}
