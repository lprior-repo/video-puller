import deployment/checks.{type Health, type Installation}
import deployment/plist
import envoy
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/result
import infra/platform
import simplifile
import tooling/system

const repository = "https://github.com/lprior-repo/video-puller.git"

const label = "local.video-puller.updater"

pub type Effects {
  Effects(
    run: fn(List(String), String, Int) -> Result(String, String),
    ci: fn(String, String) -> Result(String, String),
    health: fn(Installation) -> Result(Health, String),
  )
}

pub fn effects() -> Effects {
  Effects(
    run: fn(args, cwd, timeout) {
      case args {
        [program, ..rest] -> system.checked(program, rest, cwd, timeout)
        [] -> Error("Missing command")
      }
    },
    ci: checks.require_ci,
    health: fn(installation) { checks.wait_health(installation, 5000) },
  )
}

pub fn once(
  installation: Installation,
  effect: Effects,
) -> Result(json.Json, String) {
  use _ <- result.try(effect.run(
    ["launchctl", "print", installation.target],
    "",
    10_000,
  ))
  use health <- result.try(effect.health(installation))
  case
    health.downloads == "running" && !checks.checkpoint_supported(installation)
  {
    True ->
      Ok(
        json.object([
          #("status", json.string("deferred")),
          #("reason", json.string("subscription poll is active")),
        ]),
      )
    False -> {
      let source = installation.app <> "/deployment-source"
      use _ <- result.try(
        case simplifile.is_directory(source) |> result.unwrap(False) {
          True -> Ok("")
          False ->
            effect.run(
              [
                "git",
                "clone",
                "--branch",
                "main",
                "--single-branch",
                repository,
                source,
              ],
              "",
              300_000,
            )
        },
      )
      use _ <- result.try(effect.run(
        ["git", "fetch", "origin", "main"],
        source,
        300_000,
      ))
      use revision <- result.try(effect.run(
        ["git", "rev-parse", "FETCH_HEAD"],
        source,
        5000,
      ))
      use manifest <- result.try(
        simplifile.read(installation.app <> "/RELEASE.json")
        |> result.replace_error("Installed release identity is unavailable"),
      )
      use current <- result.try(
        json.parse(manifest, decode.at(["commit"], decode.string))
        |> result.replace_error("Installed release identity is invalid"),
      )
      case revision == current {
        True ->
          Ok(
            json.object([
              #("status", json.string("current")),
              #("commit", json.string(current)),
            ]),
          )
        False -> {
          use _ <- result.try(effect.ci(source, revision))
          use _ <- result.try(effect.run(
            ["git", "checkout", "--detach", revision],
            source,
            30_000,
          ))
          use _ <- result.try(effect.run(
            [
              "gleam",
              "run",
              "-m",
              "macos_deploy_cli",
              "--",
              "--source",
              source,
              "--agent",
              installation.agent,
              "--wait-idle",
            ],
            source,
            5_400_000,
          ))
          Ok(
            json.object([
              #("status", json.string("deployed")),
              #("commit", json.string(revision)),
            ]),
          )
        }
      }
    }
  }
}

/// The updater's own shipment survives replacement of the application's shipment.
pub fn install(installation: Installation) -> Result(json.Json, String) {
  use home <- result.try(
    envoy.get("HOME") |> result.replace_error("Home directory is unavailable"),
  )
  use erl <- result.try(platform.find_executable("erl"))
  let updater = installation.app <> "/bin/updater-shipment"
  let updater_agent = home <> "/Library/LaunchAgents/" <> label <> ".plist"
  let target = "gui/" <> int.to_string(system.current_uid()) <> "/" <> label
  case simplifile.is_file(updater_agent) |> result.unwrap(False) {
    False -> Nil
    True -> {
      let _ = system.checked("launchctl", ["bootout", target], "", 45_000)
      Nil
    }
  }
  use _ <- result.try(system.remove_tree(updater))
  use _ <- result.try(system.copy_tree(
    installation.app <> "/build/erlang-shipment",
    updater,
  ))
  use directories <- result.try(
    simplifile.read_directory(updater)
    |> result.replace_error("Cannot enumerate updater shipment"),
  )
  let code_paths =
    directories
    |> list.map(fn(name) { updater <> "/" <> name <> "/ebin" })
    |> list.filter(fn(path) {
      simplifile.is_directory(path) |> result.unwrap(False)
    })
  let arguments =
    list.append(
      [erl, "+S", "1:1", "+SDcpu", "1", "+SDio", "1", "-noshell", "-pa"],
      list.append(code_paths, [
        "-s",
        "macos_updater_cli",
        "main",
        "-s",
        "init",
        "stop",
        "-extra",
        "--once",
        "--agent",
        installation.agent,
      ]),
    )
  let logs = installation.app <> "/deployments"
  use _ <- result.try(system.private_directory(logs))
  use _ <- result.try(
    list.try_each(["updater.log", "updater-error.log"], fn(name) {
      let path = logs <> "/" <> name
      case simplifile.is_file(path) |> result.unwrap(False) {
        True -> system.change_mode(path, 384)
        False -> system.atomic_write(path, "")
      }
    }),
  )
  let config =
    plist.document([
      #("Label", plist.string_value(label)),
      #("ProgramArguments", plist.strings(arguments)),
      #("WorkingDirectory", plist.string_value(installation.app)),
      #("RunAtLoad", "<true/>"),
      #("StartInterval", "<integer>300</integer>"),
      #(
        "EnvironmentVariables",
        plist.string_dictionary([
          #(
            "PATH",
            checks.env(installation, "PATH", "/opt/homebrew/bin:/usr/bin:/bin"),
          ),
          #("HOME", home),
          #("ERL_CRASH_DUMP", "/dev/null"),
        ]),
      ),
      #("StandardOutPath", plist.string_value(logs <> "/updater.log")),
      #("StandardErrorPath", plist.string_value(logs <> "/updater-error.log")),
    ])
  use _ <- result.try(system.atomic_write(updater_agent, config))
  use _ <- result.try(system.checked(
    "launchctl",
    ["bootstrap", "gui/" <> int.to_string(system.current_uid()), updater_agent],
    "",
    30_000,
  ))
  Ok(
    json.object([
      #("installed", json.bool(True)),
      #("label", json.string(label)),
      #("check_interval_seconds", json.int(300)),
      #("waits_for_active_poll", json.bool(True)),
      #("requires_exact_main_ci", json.bool(True)),
    ]),
  )
}
