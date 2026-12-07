import deployment/checks
import deployment/redeploy
import engine/update_checkpoint
import envoy
import gleam/io
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import infra/platform
import simplifile
import tooling/system

pub fn main() -> Nil {
  let args = system.arguments()
  let outcome = case
    list.contains(args, "--help") || list.contains(args, "-h")
  {
    True ->
      Ok(json.string(
        "Usage: gleam run -m macos_deploy_cli -- [--check] [--source PATH] [--agent PATH] [--wait-idle]",
      ))
    False -> execute(args)
  }
  case outcome {
    Ok(value) -> io.println(json.to_string(value))
    Error(message) -> {
      io.println("Redeployment failed: " <> message)
      system.halt(1)
    }
  }
}

pub fn option(
  arguments: List(String),
  name: String,
  fallback: String,
) -> String {
  case arguments {
    [key, value, ..] if key == name -> value
    [_, ..rest] -> option(rest, name, fallback)
    [] -> fallback
  }
}

fn execute(arguments: List(String)) -> Result(json.Json, String) {
  let home = envoy.get("HOME") |> result.unwrap("")
  let agent =
    option(
      arguments,
      "--agent",
      home <> "/Library/LaunchAgents/local.video-puller.plist",
    )
  use installation <- result.try(checks.read_installation(agent))
  let directory = installation.app <> "/deployments"
  use _ <- result.try(system.private_directory(directory))
  use lock <- result.try(system.acquire_lock(directory <> "/.lock"))
  system.protect(
    fn() {
      use _ <- result.try(checks.verify_storage(installation))
      use _ <- result.try(system.checked(
        "launchctl",
        ["print", installation.target],
        "",
        5000,
      ))
      case list.contains(arguments, "--check") {
        True -> {
          use _ <- result.try(checks.wait_health(installation, 45_000))
          use plex <- result.try(checks.verify_plex(installation))
          Ok(json.object([#("healthy", json.bool(True)), #("plex", plex)]))
        }
        False ->
          build_and_activate(
            installation,
            option(arguments, "--source", platform.absolute_path(".")),
            list.contains(arguments, "--wait-idle"),
          )
      }
    },
    fn() { system.release_lock(lock) },
  )
}

fn build_and_activate(
  installation: checks.Installation,
  source: String,
  wait_idle: Bool,
) -> Result(json.Json, String) {
  use clean <- result.try(system.checked(
    "git",
    ["status", "--porcelain"],
    source,
    5000,
  ))
  case clean {
    "" -> {
      use revision <- result.try(system.checked(
        "git",
        ["rev-parse", "HEAD"],
        source,
        5000,
      ))
      use ci_url <- result.try(checks.require_ci(source, revision))
      let transaction =
        installation.app
        <> "/deployments/"
        <> system.unique()
        <> "-"
        <> string.slice(revision, 0, 8)
      use _ <- result.try(system.private_directory(transaction))
      let log = transaction <> "/build.log"
      use _ <- result.try(system.atomic_write(log, ""))
      io.println("Building and testing " <> string.slice(revision, 0, 8))
      use _ <- result.try(log_command("just", ["ci"], source, log))
      use _ <- result.try(log_command(
        "gleam",
        ["export", "erlang-shipment"],
        source,
        log,
      ))
      use clean <- result.try(system.checked(
        "git",
        ["status", "--porcelain"],
        source,
        5000,
      ))
      use current <- result.try(system.checked(
        "git",
        ["rev-parse", "HEAD"],
        source,
        5000,
      ))
      case clean == "" && current == revision {
        False -> Error("Source changed during build; installation unchanged")
        True -> {
          let stage = transaction <> "/staged"
          use _ <- result.try(redeploy.stage_release(source, stage, revision))
          use _ <- result.try(checks.verify_storage(installation))
          use _ <- result.try(checks.verify_plex(installation))
          activate_when_ready(
            installation,
            stage,
            revision,
            ci_url,
            transaction,
            wait_idle,
          )
        }
      }
    }
    _ -> Error("Commit or stash source changes before redeploying")
  }
}

fn activate_when_ready(
  installation: checks.Installation,
  stage: String,
  revision: String,
  ci_url: String,
  transaction: String,
  wait_idle: Bool,
) -> Result(json.Json, String) {
  use health <- result.try(checks.wait_health(installation, 45_000))
  case checks.checkpoint_supported(installation) {
    False ->
      case wait_idle && health.downloads == "running" {
        True -> Error("Subscription poll became active; installation unchanged")
        False ->
          activate_release(installation, stage, revision, ci_url, transaction)
      }
    True -> {
      let root = checks.env(installation, "DATA_DIR", "")
      use _ <- result.try(update_checkpoint.hold(root))
      system.protect(
        fn() {
          use _ <- result.try(wait_checkpoint(
            installation,
            system.monotonic_ms() + 3_900_000,
          ))
          activate_release(installation, stage, revision, ci_url, transaction)
        },
        fn() { update_checkpoint.release(root) },
      )
    }
  }
}

fn wait_checkpoint(
  installation: checks.Installation,
  deadline: Int,
) -> Result(Nil, String) {
  use health <- result.try(checks.wait_health(installation, 10_000))
  case health.downloads, system.monotonic_ms() < deadline {
    "running", True -> {
      system.sleep(2000)
      wait_checkpoint(installation, deadline)
    }
    "running", False ->
      Error("No safe download checkpoint was reached; installation unchanged")
    _, _ -> Ok(Nil)
  }
}

fn activate_release(
  installation: checks.Installation,
  stage: String,
  revision: String,
  ci_url: String,
  transaction: String,
) -> Result(json.Json, String) {
  io.println("Activating tested release; preserving every LaunchAgent setting")
  let outcome =
    redeploy.activate(installation, stage, revision, redeploy.effects())
  let record = case outcome {
    Ok(value) ->
      json.object([#("result", value), #("ci_url", json.string(ci_url))])
    Error(message) ->
      json.object([
        #("commit", json.string(revision)),
        #("deployed", json.bool(False)),
        #("rollback_attempted", json.bool(True)),
        #("error", json.string(message)),
      ])
  }
  let _ = redeploy.write_json(transaction <> "/result.json", record)
  outcome
}

fn log_command(
  command: String,
  arguments: List(String),
  source: String,
  log: String,
) -> Result(Nil, String) {
  use output <- result.try(system.run(command, arguments, source, "", 600_000))
  use _ <- result.try(
    simplifile.append(log, output.output)
    |> result.replace_error("Cannot write build log"),
  )
  case output.exit_code {
    0 -> Ok(Nil)
    _ -> Error("Build command failed: " <> command)
  }
}
