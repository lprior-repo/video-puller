/// Stop the application before an external data disk can fill or disappear.
import engine/shell
import envoy
import gleam/erlang/process
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import infra/platform

pub fn check() -> Result(Nil, String) {
  use available <- result.try(free_space_kib())
  let reserve = reserve_kib()
  case available {
    None -> Ok(Nil)
    Some(free) if free >= reserve -> Ok(Nil)
    Some(_) ->
      Error("External drive is below the free-space reserve; downloads stopped")
  }
}

/// Read space only after verifying the configured volume identity.
pub fn free_space_kib() -> Result(Option(Int), String) {
  use _ <- result.try(check_volume())
  let path = case envoy.get("STORAGE_CHECK_PATH") {
    Ok(path) if path != "" -> Ok(path)
    _ -> envoy.get("STORAGE_VOLUME")
  }
  case path, platform.is_windows() {
    Error(_), _ | Ok(""), _ -> Ok(None)
    Ok(volume), True -> {
      use output <- result.try(platform.windows_command(["free-space", volume]))
      case int.parse(string.trim(output)) {
        Ok(free) if free >= 0 -> Ok(Some(free))
        _ -> Error("Cannot check media-drive free space; downloads stopped")
      }
    }
    Ok(volume), False -> {
      use output <- result.try(command("df", ["-k", volume]))
      let row =
        output
        |> string.trim
        |> string.split("\n")
        |> list.reverse
        |> list.first
        |> result.unwrap("")
      let columns =
        row |> string.split(" ") |> list.filter(fn(value) { value != "" })
      case columns {
        [_, _, _, available, ..] -> {
          case int.parse(available) {
            Ok(free) if free >= 0 -> Ok(Some(free))
            _ ->
              Error("Cannot check external-drive free space; downloads stopped")
          }
        }
        _ -> Error("Cannot check external-drive free space; downloads stopped")
      }
    }
  }
}

/// Keep the safety reserve positive even for malformed environment settings.
pub fn reserve_kib() -> Int {
  envoy.get("MIN_FREE_GB")
  |> result.unwrap("50")
  |> int.parse
  |> result.unwrap(50)
  |> int.max(1)
  |> fn(gib) { gib * 1024 * 1024 }
}

/// Verify identity before cleanup even when the free-space reserve is low.
/// Downloads still require the full `check`; deletion can recover space on
/// the verified external disk before a new downloader is allowed to start.
pub fn check_volume() -> Result(Nil, String) {
  case envoy.get("STORAGE_VOLUME") {
    Error(_) | Ok("") -> Ok(Nil)
    Ok(volume) -> {
      let uuid = envoy.get("STORAGE_VOLUME_UUID") |> result.unwrap("")
      use matches <- result.try(case platform.is_windows() {
        True -> {
          use actual <- result.try(
            platform.windows_command(["volume-id", volume]),
          )
          Ok(
            uuid != ""
            && string.lowercase(string.trim(actual)) == string.lowercase(uuid),
          )
        }
        False -> {
          use info <- result.try(
            command("diskutil", ["info", "-plist", volume]),
          )
          Ok(
            plist_value(info, "MountPoint") == volume
            && plist_value(info, "VolumeUUID") == uuid
            && uuid != "",
          )
        }
      })
      case matches {
        True -> Ok(Nil)
        False ->
          Error(
            "The configured external drive is missing or has changed; downloads stopped",
          )
      }
    }
  }
}

/// Runs as a linked BEAM process; launchd retries after storage is available.
pub fn start() -> process.Pid {
  process.spawn(loop)
}

fn loop() -> Nil {
  process.sleep(5000)
  case check() {
    Ok(_) -> loop()
    Error(error) -> {
      io.println("STORAGE GUARD: " <> error)
      stop_download_processes()
      halt(75)
    }
  }
}

fn command(name: String, args: List(String)) -> Result(String, String) {
  case probe(name, args) {
    Ok(output) -> Ok(output)
    Error(first_error) -> {
      // A transient command failure can interrupt a long poll on a healthy
      // drive. Retry once before failing closed. The returned identity and
      // free space are still checked by the caller.
      process.sleep(150)
      case probe(name, args) {
        Ok(output) -> Ok(output)
        Error(second_error) ->
          Error(
            "Cannot verify external storage with "
            <> name
            <> " ("
            <> first_error
            <> "; "
            <> second_error
            <> "); downloads stopped",
          )
      }
    }
  }
}

fn probe(name: String, args: List(String)) -> Result(String, String) {
  case shell.run_with_timeout(name, args, 5000) {
    Ok(output) if output.exit_code == 0 -> Ok(output.stdout)
    Ok(output) -> Error("exit " <> int.to_string(output.exit_code))
    Error(shell.ExecutionError(message)) ->
      case string.contains(string.lowercase(message), "timeout") {
        True -> Error("timed out")
        False -> Error("execution failed")
      }
    Error(shell.InvalidCommand(_)) -> Error("invalid command")
  }
}

fn plist_value(content: String, key: String) -> String {
  case string.split(content, "<key>" <> key <> "</key>") {
    [_, value, ..] -> {
      case string.split(value, "<string>") {
        [_, value, ..] ->
          string.split(value, "</string>") |> list.first |> result.unwrap("")
        _ -> ""
      }
    }
    _ -> ""
  }
}

@external(erlang, "shell_ffi", "stop_download_processes")
fn stop_download_processes() -> Nil

@external(erlang, "erlang", "halt")
fn halt(code: Int) -> Nil
