import deployment/auto_redeploy
import deployment/checks
import envoy
import gleam/io
import gleam/json
import gleam/list
import gleam/result
import macos_deploy_cli
import tooling/system

pub fn main() -> Nil {
  let args = system.arguments()
  case list.contains(args, "--help") || list.contains(args, "-h") {
    True ->
      io.println(
        "Usage: gleam run -m macos_updater_cli -- (--install|--once) [--agent PATH]",
      )
    False -> execute(args)
  }
}

fn execute(args: List(String)) -> Nil {
  let home = envoy.get("HOME") |> result.unwrap("")
  let result = {
    use installation <- result.try(
      checks.read_installation(macos_deploy_cli.option(
        args,
        "--agent",
        home <> "/Library/LaunchAgents/local.video-puller.plist",
      )),
    )
    case list.contains(args, "--install"), list.contains(args, "--once") {
      True, False -> auto_redeploy.install(installation)
      False, True -> auto_redeploy.once(installation, auto_redeploy.effects())
      _, _ -> Error("Choose exactly one action: --install or --once")
    }
  }
  case result {
    Ok(value) -> io.println(json.to_string(value))
    Error(message) -> {
      io.println("Automatic deployment deferred: " <> message)
      system.halt(1)
    }
  }
}
