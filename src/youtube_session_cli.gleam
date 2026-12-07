import deployment/youtube_session
import envoy
import gleam/io
import gleam/list
import gleam/result
import macos_deploy_cli
import tooling/system

pub fn main() -> Nil {
  let args = system.arguments()
  case list.contains(args, "--help") || list.contains(args, "-h") {
    True ->
      io.println(
        "Usage: gleam run -m youtube_session_cli -- [--browser chrome|firefox|safari] [--output PATH]",
      )
    False -> export(args)
  }
}

fn export(args: List(String)) -> Nil {
  let home = envoy.get("HOME") |> result.unwrap("")
  let fallback = case envoy.get("YOUTUBE_COOKIE_FILE") {
    Ok(value) if value != "" -> value
    _ ->
      home
      <> "/Library/Application Support/video-puller/auth/youtube.cookies.txt"
  }
  let output = macos_deploy_cli.option(args, "--output", fallback)
  let browser = macos_deploy_cli.option(args, "--browser", "chrome")
  let #(code, message) =
    youtube_session.export(output, browser) |> youtube_session.outcome
  io.println(message)
  case code {
    0 -> Nil
    _ -> system.halt(code)
  }
}
