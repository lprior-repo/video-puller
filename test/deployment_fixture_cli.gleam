/// Filesystem-only native command doubles used by the Gleam installer scenarios.
import deployment/plist
import envoy
import gleam/dynamic/decode
import gleam/io
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import infra/platform
import simplifile
import tooling/system

fn env(name: String) -> String {
  envoy.get(name) |> result.unwrap("")
}

fn executable(path: String) -> Nil {
  let assert Ok(_) = simplifile.create_directory_all(platform.dirname(path))
  let assert Ok(_) = simplifile.write(path, "#!/bin/sh\nexit 0\n")
  let assert Ok(_) = system.change_mode(path, 493)
  Nil
}

pub fn main() -> Nil {
  let assert [name, ..args] = system.arguments()
  let assert Ok(_) =
    simplifile.append(
      env("COMMAND_LOG"),
      json.to_string(json.array([name, ..args], json.string)) <> "\n",
    )
  let _ = case name {
    "brew" ->
      case args {
        ["--prefix"] -> io.println(env("BREW_PREFIX"))
        ["list", "--formula", "yt-dlp"] -> system.halt(1)
        ["list", "--formula", _] -> Nil
        ["install", "yt-dlp"] ->
          case env("MISSING_YT_DLP") {
            "1" -> Nil
            _ -> executable(env("BREW_PREFIX") <> "/bin/yt-dlp")
          }
        _ -> panic as "Unexpected Homebrew action"
      }
    "pipx" -> {
      let assert ["install", "ytdl-sub"] = args
      executable(env("HOME") <> "/.local/bin/ytdl-sub")
    }
    "erl" -> io.println("28")
    "uname" -> io.println("Linux")
    "curl" -> Nil
    "plutil" -> {
      let assert ["-lint", path] = args
      let assert Ok(xml) = simplifile.read(path)
      let assert Ok(_) = plist.decode(xml)
      case env("FAIL_PLUTIL") {
        "1" -> system.halt(1)
        _ -> Nil
      }
    }
    "rsync" -> {
      let assert [target, source, ..reversed] = list.reverse(args)
      let assert [
        "-a",
        "--delete",
        "--include",
        "build/",
        "--include",
        "build/erlang-shipment/***",
        "--include",
        "priv/***",
        "--include",
        "gleam.toml",
        "--exclude",
        "*",
      ] = list.reverse(reversed)
      list.each(["build/erlang-shipment", "priv"], fn(relative) {
        let destination = platform.join(target, relative)
        let assert Ok(_) = system.remove_tree(destination)
        let assert Ok(_) =
          system.copy_tree(platform.join(source, relative), destination)
        Nil
      })
      let assert Ok(_) =
        system.copy_tree(
          platform.join(source, "gleam.toml"),
          platform.join(target, "gleam.toml"),
        )
      Nil
    }
    "sudo" -> {
      let assert True =
        args
        == [
          "-u",
          "video-puller",
          "env",
          "HOME=" <> env("TEST_DATA_DIR"),
          "XDG_CACHE_HOME=" <> env("TEST_DATA_DIR") <> "/.cache",
          "gleam",
          "export",
          "erlang-shipment",
        ]
      let assert Ok(contents) = simplifile.read(env("COMMAND_LOG"))
      let calls =
        string.split(contents, "\n")
        |> list.filter_map(fn(line) {
          json.parse(line, decode.list(decode.string))
        })
      let assert True =
        list.any(calls, fn(call) {
          case call {
            ["chown", "-R", "video-puller:video-puller", path] ->
              system.canonical_path(path) == system.canonical_path(".")
            _ -> False
          }
        })
      let assert Ok(True) = simplifile.is_file("gleam.toml")
      Nil
    }
    "id" | "chown" | "systemctl" | "gleam" -> {
      let assert "1" = env("TEST_LINUX")
      Nil
    }
    _ -> panic as "Unexpected external installer action"
  }
  system.halt(0)
}
