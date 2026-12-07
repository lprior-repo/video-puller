import deployment/plist
import deployment/support
import gleam/dict
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import gleeunit/should
import infra/db
import infra/platform
import simplifile
import tooling/system

type Fixture {
  Fixture(
    root: String,
    source: String,
    install: String,
    data: String,
    bin: String,
    plist: String,
    log: String,
    env: List(#(String, String)),
  )
}

fn quote(value: String) -> String {
  "'" <> string.replace(value, "'", "'\"'\"'") <> "'"
}

fn fixture(root: String) -> Fixture {
  let repository = platform.absolute_path(".")
  let assert Ok(erl) = platform.find_executable("erl")
  let assert Ok(packages) =
    simplifile.read_directory(repository <> "/build/dev/erlang")
  let paths =
    packages
    |> list.map(fn(name) {
      repository <> "/build/dev/erlang/" <> name <> "/ebin"
    })
    |> list.filter(fn(path) {
      simplifile.is_directory(path) |> result.unwrap(False)
    })
    |> list.map(quote)
    |> string.join(" ")
  let bin = root <> "/brew & <runtime>/bin"
  list.each(
    [
      "brew",
      "pipx",
      "erl",
      "uname",
      "curl",
      "plutil",
      "rsync",
      "git",
      "launchctl",
      "sudo",
      "id",
      "chown",
      "systemctl",
      "gleam",
      "useradd",
    ],
    fn(command) {
      let path = bin <> "/" <> command
      support.write(
        path,
        "#!/bin/sh\nexec "
          <> quote(erl)
          <> " +S 1:1 +SDcpu 1 +SDio 1 -noshell -pa "
          <> paths
          <> " -s deployment_fixture_cli main -s init stop -extra "
          <> quote(command)
          <> " \"$@\"\n",
      )
      let assert Ok(_) = system.change_mode(path, 493)
      Nil
    },
  )
  let home = root <> "/home & <user>"
  let source = root <> "/checkout"
  let assert Ok(_) = simplifile.create_directory_all(home)
  support.write(source <> "/gleam.toml", "name = \"test\"\n")
  support.write(
    source <> "/build/erlang-shipment/entrypoint.sh",
    "new release\n",
  )
  support.write(source <> "/priv/static/app.css", "new static asset\n")
  support.write(
    source <> "/deploy/video-puller.service",
    support.read("deploy/video-puller.service"),
  )
  let install = root <> "/install & <app>"
  let data = root <> "/data & <media>"
  let log = root <> "/commands.jsonl"
  let environment = [
    #("HOME", home),
    #("PATH", bin <> ":/usr/bin:/bin"),
    #("COMMAND_LOG", log),
    #("BREW_PREFIX", platform.dirname(bin)),
    #("INSTALL_DIR", install),
    #("DATA_DIR", data),
    #("PLIST_DIR", root <> "/agents"),
    #("ALLOW_NON_MAC", "1"),
    #("PORT", "8197"),
    #("YOUTUBE_COOKIE_FILE", ""),
    #("YOUTUBE_SESSION_BROWSER", ""),
    #("SUBSCRIPTION_BACKFILL", ""),
    #("SUBSCRIPTION_WORKERS", ""),
    #("BASH_ENV", ""),
    #("ENV", ""),
  ]
  Fixture(
    root,
    source,
    install,
    data,
    bin,
    root <> "/agents/local.video-puller.plist",
    log,
    environment,
  )
}

fn setting(value: Fixture, key: String, setting: String) -> Fixture {
  Fixture(
    ..value,
    env: list.append(list.filter(value.env, fn(item) { item.0 != key }), [
      #(key, setting),
    ]),
  )
}

fn replace_setting(script: String, name: String, value: String) -> String {
  let lines = string.split(script, "\n")
  lines
  |> list.filter(fn(line) { string.starts_with(line, name <> "=") })
  |> list.length
  |> should.equal(1)
  lines
  |> list.map(fn(line) {
    case string.starts_with(line, name <> "=") {
      True -> name <> "=" <> quote(value)
      False -> line
    }
  })
  |> string.join("\n")
}

fn macos(value: Fixture, replacement: Bool) -> system.CommandResult {
  let home = value.env |> list.key_find("HOME") |> result.unwrap("")
  let script =
    support.read("deploy/macos/install.sh")
    |> replace_setting("LAUNCH_PATH", value.bin <> ":" <> home <> "/.local/bin")
  let path = value.root <> "/macos-install.sh"
  support.write(path, script)
  let flag = case replacement {
    True -> "-s"
    False -> "-u"
  }
  let unset =
    ["YOUTUBE_COOKIE_FILE", "YOUTUBE_SESSION_BROWSER", "SUBSCRIPTION_BACKFILL"]
    |> list.filter(fn(key) {
      !{ list.key_find(value.env, key) |> result.is_ok }
    })
    |> list.flat_map(fn(key) { ["-u", key] })
  let explicit_empty =
    value.env
    |> list.filter_map(fn(entry) {
      case entry {
        #("YOUTUBE_SESSION_BROWSER", "") -> Ok("YOUTUBE_SESSION_BROWSER=")
        _ -> Error(Nil)
      }
    })
  let assert Ok(output) =
    system.run_with_env(
      "env",
      list.append(list.append(unset, explicit_empty), [
        "bash",
        "-c",
        "shopt "
          <> flag
          <> " patsub_replacement 2>/dev/null || true; source \"$1\"",
        "installer-test",
        path,
      ]),
      value.source,
      value.env,
      "",
      90_000,
    )
  output
}

fn linux(value: Fixture) -> Nil {
  let script =
    support.read("deploy/install.sh")
    |> replace_setting("INSTALL_DIR", value.install)
    |> replace_setting("DATA_DIR", value.data)
    |> replace_setting("SYSTEMD_DIR", value.root <> "/systemd")
  let guard =
    "if [[ $EUID -ne 0 ]]; then\n   error \"This script must be run as root (use sudo)\"\nfi"
  string.contains(script, guard) |> should.be_true
  let script =
    string.replace(
      script,
      guard,
      "# Root check bypassed only in this isolated test copy.",
    )
  let path = value.root <> "/linux-install.sh"
  support.write(path, script)
  let assert Ok(_) = simplifile.create_directory_all(value.root <> "/systemd")
  let value =
    value |> setting("TEST_LINUX", "1") |> setting("TEST_DATA_DIR", value.data)
  let assert Ok(output) =
    system.run_with_env("bash", [path], value.source, value.env, "", 90_000)
  case output.exit_code {
    0 -> Nil
    _ -> panic as output.output
  }
}

fn plist_value(value: Fixture) -> String {
  let assert Ok(properties) = plist.decode(support.read(value.plist))
  json.to_string(properties)
}

fn environment(value: Fixture) -> dict.Dict(String, String) {
  let assert Ok(environment) =
    json.parse(
      plist_value(value),
      decode.at(
        ["EnvironmentVariables"],
        decode.dict(decode.string, decode.string),
      ),
    )
  environment
}

fn commands(value: Fixture) -> List(List(String)) {
  support.read(value.log)
  |> string.split("\n")
  |> list.filter_map(fn(line) { json.parse(line, decode.list(decode.string)) })
}

pub fn macos_escapes_paths_and_builds_private_session_defaults_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let result = macos(value, True)
    case result.exit_code {
      0 -> Nil
      _ -> panic as result.output
    }
    let properties = plist_value(value)
    json.parse(properties, decode.at(["WorkingDirectory"], decode.string))
    |> should.equal(Ok(value.install))
    json.parse(
      properties,
      decode.at(["ProgramArguments"], decode.list(decode.string)),
    )
    |> should.equal(
      Ok([value.install <> "/build/erlang-shipment/entrypoint.sh", "run"]),
    )
    let env = environment(value)
    dict.get(env, "DATA_DIR") |> should.equal(Ok(value.data))
    dict.get(env, "DB_PATH")
    |> should.equal(Ok(value.data <> "/video_eater.db"))
    dict.get(env, "SUBSCRIPTION_WORKERS") |> should.equal(Ok("1"))
    dict.get(env, "YOUTUBE_COOKIE_FILE") |> should.equal(Ok(""))
    dict.get(env, "YOUTUBE_SESSION_BROWSER") |> should.equal(Ok(""))
    dict.has_key(env, "YOUTUBE_SESSION_PYTHON") |> should.be_false
    dict.has_key(env, "YOUTUBE_SESSION_HELPER") |> should.be_false
    dict.get(env, "STATE_BACKUP_DIR")
    |> should.equal(Ok(
      root
      <> "/home & <user>/Library/Application Support/video-puller/state-backups",
    ))
    json.parse(properties, decode.at(["StandardOutPath"], decode.string))
    |> should.equal(Ok(value.data <> "/logs/video-puller.log"))
    list.contains(commands(value), ["brew", "install", "yt-dlp"])
    |> should.be_true
    list.contains(commands(value), ["pipx", "install", "ytdl-sub"])
    |> should.be_true
  })
}

pub fn macos_escape_works_without_replacement_expansion_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let result = macos(value, False)
    case result.exit_code {
      0 -> Nil
      _ -> panic as result.output
    }
    json.parse(
      plist_value(value),
      decode.at(["WorkingDirectory"], decode.string),
    )
    |> should.equal(Ok(value.install))
  })
}

pub fn macos_explicit_session_settings_are_preserved_test() {
  support.with_directory(fn(root) {
    let value =
      fixture(root)
      |> setting(
        "YOUTUBE_COOKIE_FILE",
        root <> "/private & <session>/cookies.txt",
      )
      |> setting("YOUTUBE_SESSION_BROWSER", "chrome")
      |> setting("SUBSCRIPTION_BACKFILL", "false")
    let result = macos(value, True)
    case result.exit_code {
      0 -> Nil
      _ -> panic as result.output
    }
    let env = environment(value)
    dict.get(env, "YOUTUBE_COOKIE_FILE")
    |> should.equal(Ok(root <> "/private & <session>/cookies.txt"))
    dict.get(env, "YOUTUBE_SESSION_BROWSER") |> should.equal(Ok("chrome"))
    dict.get(env, "SUBSCRIPTION_BACKFILL") |> should.equal(Ok("false"))
  })
}

pub fn macos_upgrade_keeps_previously_authorized_session_test() {
  case simplifile.is_file("/usr/libexec/PlistBuddy") {
    Ok(True) ->
      support.with_directory(fn(root) {
        let value = fixture(root)
        let previous = [
          #("YOUTUBE_COOKIE_FILE", root <> "/private & <session>/cookies.txt"),
          #("YOUTUBE_SESSION_BROWSER", "chrome"),
          #("SUBSCRIPTION_BACKFILL", "false"),
        ]
        support.write(
          value.plist,
          plist.document([
            #("EnvironmentVariables", plist.string_dictionary(previous)),
          ]),
        )
        let value =
          Fixture(
            ..value,
            env: list.filter(value.env, fn(item) {
              !{ list.key_find(previous, item.0) |> result.is_ok }
            }),
          )
        let output = macos(value, True)
        case output.exit_code {
          0 -> Nil
          _ -> panic as output.output
        }
        let current = environment(value)
        list.each(previous, fn(item) {
          dict.get(current, item.0) |> should.equal(Ok(item.1))
        })
      })
    _ -> Nil
  }
}

pub fn macos_incomplete_refresh_keeps_previous_agent_test() {
  support.with_directory(fn(root) {
    let value = fixture(root) |> setting("YOUTUBE_SESSION_BROWSER", "chrome")
    support.write(value.plist, "existing launch agent")
    let output = macos(value, True)
    { output.exit_code != 0 } |> should.be_true
    string.contains(output.output, "Automatic session refresh requires")
    |> should.be_true
    support.read(value.plist) |> should.equal("existing launch agent")
  })
}

pub fn macos_explicit_empty_browser_disables_refresh_test() {
  support.with_directory(fn(root) {
    let value = fixture(root) |> setting("YOUTUBE_SESSION_BROWSER", "")
    support.write(
      value.plist,
      plist.document([
        #(
          "EnvironmentVariables",
          plist.string_dictionary([#("YOUTUBE_SESSION_BROWSER", "chrome")]),
        ),
      ]),
    )
    let output = macos(value, True)
    case output.exit_code {
      0 -> Nil
      _ -> panic as output.output
    }
    dict.get(environment(value), "YOUTUBE_SESSION_BROWSER")
    |> should.equal(Ok(""))
  })
}

pub fn macos_prebuilt_upgrade_preserves_data_without_build_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    support.write(
      value.install <> "/build/erlang-shipment/stale.beam",
      "old release",
    )
    support.write(value.install <> "/data/keep.txt", "preserved")
    let output = macos(value, True)
    case output.exit_code {
      0 -> Nil
      _ -> panic as output.output
    }
    let actions = commands(value)
    list.any(actions, fn(args) {
      case args {
        ["rsync", ..] -> True
        _ -> False
      }
    })
    |> should.be_true
    list.any(actions, fn(args) {
      case args {
        ["git", ..] | ["gleam", ..] -> True
        _ -> False
      }
    })
    |> should.be_false
    support.read(value.install <> "/data/keep.txt") |> should.equal("preserved")
    support.read(value.install <> "/build/erlang-shipment/entrypoint.sh")
    |> should.equal("new release\n")
  })
}

pub fn macos_missing_dependencies_preserve_previous_agent_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let assert Ok(_) = simplifile.delete(value.bin <> "/brew")
    let output = macos(value, True)
    { output.exit_code != 0 } |> should.be_true
    string.contains(output.output, "Homebrew is required: https://brew.sh")
    |> should.be_true
    simplifile.is_file(value.plist) |> should.equal(Ok(False))
  })
  support.with_directory(fn(root) {
    let value = fixture(root) |> setting("MISSING_YT_DLP", "1")
    support.write(value.plist, "existing launch agent")
    let output = macos(value, True)
    { output.exit_code != 0 } |> should.be_true
    string.contains(
      output.output,
      "yt-dlp is not available on the LaunchAgent PATH",
    )
    |> should.be_true
    support.read(value.plist) |> should.equal("existing launch agent")
    list.any(commands(value), fn(args) {
      case args {
        ["rsync", ..] -> True
        _ -> False
      }
    })
    |> should.be_false
  })
}

pub fn macos_invalid_plist_preserves_previous_agent_and_cleans_stage_test() {
  support.with_directory(fn(root) {
    let value = fixture(root) |> setting("FAIL_PLUTIL", "1")
    support.write(value.plist, "existing launch agent")
    let output = macos(value, True)
    { output.exit_code != 0 } |> should.be_true
    support.read(value.plist) |> should.equal("existing launch agent")
    simplifile.read_directory(root <> "/agents")
    |> should.equal(Ok(["local.video-puller.plist"]))
  })
}

pub fn linux_database_and_sqlite_sidecars_are_private_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    linux(value)
    list.each(
      [
        #(value.data, 457),
        #(value.data <> "/library", 493),
        #(value.data <> "/.cache", 448),
        #(value.data <> "/video_eater.db", 384),
      ],
      fn(item) { system.file_mode(item.0) |> should.equal(Ok(item.1)) },
    )
    let assert Ok(connection) = db.connect(value.data <> "/video_eater.db")
    system.protect(
      fn() {
        let assert Ok(_) =
          db.exec_raw(
            connection,
            "pragma journal_mode=wal; create table test(value text)",
          )
        list.each(["", "-wal", "-shm"], fn(suffix) {
          system.file_mode(value.data <> "/video_eater.db" <> suffix)
          |> should.equal(Ok(384))
        })
      },
      fn() {
        let _ = db.close(connection)
        Nil
      },
    )
  })
}

pub fn linux_upgrade_preserves_database_and_normalizes_library_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let library = value.data <> "/library/Channel/Season 2026"
    let media = library <> "/video.mp4"
    support.write(media, "video")
    let assert Ok(_) = system.change_mode(media, 448)
    let database = value.data <> "/video_eater.db"
    support.write(database, "existing database contents")
    let assert Ok(_) = system.change_mode(database, 420)
    linux(value)
    support.read(database) |> should.equal("existing database contents")
    system.file_mode(database) |> should.equal(Ok(384))
    system.file_mode(library) |> should.equal(Ok(493))
    system.file_mode(media) |> should.equal(Ok(420))
    let actions = commands(value)
    let before_build =
      list.take_while(actions, fn(args) {
        case args {
          ["sudo", ..] -> False
          _ -> True
        }
      })
    list.contains(before_build, [
      "chown",
      "-R",
      "video-puller:video-puller",
      value.install,
    ])
    |> should.be_true
    list.contains(before_build, [
      "chown",
      "-R",
      "video-puller:video-puller",
      value.data,
    ])
    |> should.be_true
  })
}

pub fn system_unit_confines_writable_runtime_paths_test() {
  let unit = support.read("deploy/video-puller.service")
  let lines = string.split(unit, "\n")
  let assert Ok(writable) =
    list.find(lines, fn(line) { string.starts_with(line, "ReadWritePaths=") })
  let writable = string.drop_start(writable, 15)
  list.each(
    ["DB_PATH", "DATA_DIR", "HOME", "XDG_CACHE_HOME", "ERL_CRASH_DUMP"],
    fn(name) {
      let prefix = "Environment=\"" <> name <> "="
      let assert Ok(line) =
        list.find(lines, fn(line) { string.starts_with(line, prefix) })
      let path =
        line |> string.drop_start(string.length(prefix)) |> string.drop_end(1)
      { path == writable || string.starts_with(path, writable <> "/") }
      |> should.be_true
    },
  )
  list.each(
    ["ProtectSystem=strict", "ProtectHome=true", "UMask=0022"],
    fn(setting) { string.contains(unit, setting) |> should.be_true },
  )
}
