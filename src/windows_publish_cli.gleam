import envoy
import gleam/io
import gleam/result
import tooling/system
import tooling/windows_release

pub fn main() {
  let published = {
    use repository <- result.try(
      envoy.get("GITHUB_REPOSITORY")
      |> result.replace_error("GITHUB_REPOSITORY is required"),
    )
    use commit <- result.try(
      envoy.get("GITHUB_SHA") |> result.replace_error("GITHUB_SHA is required"),
    )
    case system.arguments() {
      [directory] ->
        windows_release.publish(
          repository,
          commit,
          directory,
          windows_release.github("."),
        )
      _ ->
        Error("Usage: gleam run -m windows_publish_cli -- ARTIFACT_DIRECTORY")
    }
  }
  case published {
    Ok(url) -> io.println(url)
    Error(reason) -> {
      io.println("Windows release was not published: " <> reason)
      system.halt(1)
    }
  }
}
