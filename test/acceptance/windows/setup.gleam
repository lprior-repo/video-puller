import acceptance/support/runner
import acceptance/windows/common as c
import acceptance/windows/native as n
import envoy
import gleam/dynamic/decode
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system

pub type Setup {
  Setup(
    probe: n.Probe,
    root: String,
    installer: String,
    install: String,
    media: String,
    state: String,
    port: Int,
    url: String,
    captures: String,
    menu: String,
    startup: String,
  )
}

pub fn main() -> Nil {
  runner.run([
    #("official pinned Jellyfin wizard launches and cancels", fn() {
      with_setup(vendor_wizard)
    }),
    #(
      "Setup GUI, install, running upgrade, preserved uninstall and reinstall",
      fn() { with_setup(full_lifecycle) },
    ),
  ])
}

fn with_setup(scenario: fn(Setup) -> Nil) -> Nil {
  let assert Ok(root) = system.temp_directory("VP setup Québec ")
  let probe = n.start_probe()
  let install = platform.join(root, "Application Files")
  let port = system.free_port()
  let programs =
    platform.join(c.env("APPDATA"), "Microsoft/Windows/Start Menu/Programs")
  let captures =
    envoy.get("VIDEO_PULLER_SETUP_CAPTURE_DIR")
    |> result.unwrap(platform.join(root, "captures"))
  c.directory(captures)
  let ctx =
    Setup(
      probe,
      root,
      c.env("VIDEO_PULLER_WINDOWS_SETUP"),
      install,
      platform.join(root, "My Videos Québec"),
      platform.join(install, "state"),
      port,
      "http://127.0.0.1:" <> int.to_string(port),
      captures,
      platform.join(programs, "Video Puller.lnk"),
      platform.join(programs, "Startup/Video Puller.lnk"),
    )
  system.protect(fn() { scenario(ctx) }, fn() {
    let executable = platform.join(ctx.install, "VideoPuller.exe")
    case c.exists(executable) {
      True -> {
        let _ =
          system.attempt(fn() {
            n.run(probe, executable, ["--quit"], ".", [], 65_000)
            |> c.check_output
          })
        Nil
      }
      False -> Nil
    }
    let _ = system.attempt(fn() { uninstall(ctx) })
    n.stop_probe(probe)
    let _ = system.remove_tree(root)
    Nil
  })
}

fn registrations(probe: n.Probe) -> List(String) {
  [32, 64]
  |> list.filter_map(fn(view) {
    case
      n.registry_value(
        probe,
        "Software\\Jellyfin\\Server",
        "InstallFolder",
        view,
      )
    {
      Some(path) -> Ok(path)
      None -> Error(Nil)
    }
  })
}

fn wait_button(
  ctx: Setup,
  child: n.Child,
  label: String,
  timeout: Int,
) -> n.Window {
  n.wait_window(
    ctx.probe,
    [child.pid],
    fn(window) {
      n.children(ctx.probe, window)
      |> list.any(fn(control) {
        control.visible && control.enabled && n.caption(control.title) == label
      })
    },
    timeout,
  )
}

fn wait_message(
  ctx: Setup,
  child: n.Child,
  text: String,
  timeout: Int,
) -> n.Window {
  n.wait_window(
    ctx.probe,
    [child.pid],
    fn(window) {
      n.children(ctx.probe, window)
      |> list.any(fn(control) { string.contains(control.title, text) })
    },
    timeout,
  )
}

fn capture(ctx: Setup, window: n.Window, label: String) -> Nil {
  n.capture(ctx.probe, window, platform.join(ctx.captures, label <> ".png"))
}

fn stop_child(ctx: Setup, child: n.Child) -> Nil {
  case n.poll(ctx.probe, child) {
    Some(_) -> Nil
    None -> {
      let _ =
        n.run(
          ctx.probe,
          "taskkill.exe",
          ["/PID", int.to_string(child.pid), "/T", "/F"],
          ".",
          [],
          15_000,
        )
      let _ = n.wait(ctx.probe, child, 15_000)
      Nil
    }
  }
}

fn run_setup(ctx: Setup, options: List(String)) -> Nil {
  let log = platform.join(ctx.captures, "setup-" <> system.unique() <> ".log")
  let output =
    n.run(
      ctx.probe,
      ctx.installer,
      [
        "/VERYSILENT",
        "/SUPPRESSMSGBOXES",
        "/NORESTART",
        "/SP-",
        "/DIR=" <> ctx.install,
        "/LOG=" <> log,
        ..options
      ],
      ".",
      [],
      600_000,
    )
  let assert 0 = output.code
    as case c.exists(log) {
      True -> c.read(log)
      False -> string.inspect(output)
    }
  Nil
}

fn wait_health(ctx: Setup) -> Nil {
  c.eventually("Installed desktop did not become healthy", 70_000, fn() {
    c.health(ctx.url)
  })
  let assert Ok(health) = c.get_json(ctx.url <> "/health")
  c.string_field(health, "database") |> should.equal("connected")
}

fn start(ctx: Setup) -> n.Child {
  let child =
    n.start(
      ctx.probe,
      platform.join(ctx.install, "VideoPuller.exe"),
      ["--background"],
      ".",
      [],
    )
  c.eventually("Desktop exited before readiness", 70_000, fn() {
    let assert None = n.poll(ctx.probe, child)
    c.health(ctx.url)
  })
  wait_health(ctx)
  child
}

fn stopped_by_setup(ctx: Setup, child: n.Child) -> Nil {
  let _ = n.wait(ctx.probe, child, 20_000)
  c.health(ctx.url) |> should.be_false()
}

fn uninstall(ctx: Setup) -> Nil {
  let files =
    c.names(ctx.install)
    |> list.filter(fn(name) {
      string.starts_with(name, "unins")
      && string.ends_with(string.lowercase(name), ".exe")
    })
  case files {
    [] -> Nil
    [name] -> {
      let log =
        platform.join(ctx.captures, "uninstall-" <> system.unique() <> ".log")
      let output =
        n.run(
          ctx.probe,
          platform.join(ctx.install, name),
          ["/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/LOG=" <> log],
          ".",
          [],
          120_000,
        )
      let assert 0 = output.code
        as case c.exists(log) {
          True -> c.read(log)
          False -> string.inspect(output)
        }
      c.eventually("Inno's second uninstall phase did not finish", 30_000, fn() {
        let content = simplifile.read(log) |> result.unwrap("")
        let remaining =
          c.names(ctx.install)
          |> list.filter(fn(name) {
            string.starts_with(name, "unins")
            && list.any([".exe", ".dat", ".msg"], string.ends_with(
              string.lowercase(name),
              _,
            ))
          })
        case remaining == [] && string.contains(content, "Removed all? Yes") {
          False -> False
          True ->
            case simplifile.rename(log, log <> "-completed.log") {
              Ok(_) -> True
              Error(_) -> False
            }
        }
      })
      c.exists(platform.join(ctx.install, "VideoPuller.exe"))
      |> should.be_false()
      simplifile.is_directory(platform.join(ctx.install, "releases"))
      |> result.unwrap(False)
      |> should.be_false()
      c.exists(ctx.menu) |> should.be_false()
    }
    _ -> panic as "Expected one uninstaller for private test installation"
  }
}

fn cancel_jellyfin(ctx: Setup, child: n.Child) -> Nil {
  let offer = wait_message(ctx, child, "Install Jellyfin now?", 45_000)
  capture(ctx, offer, "setup-jellyfin-offer")
  n.click(ctx.probe, offer, "Yes")
  let vendor =
    n.wait_window(
      ctx.probe,
      [child.pid],
      fn(window) {
        string.contains(window.title, "Jellyfin")
        && list.any(n.children(ctx.probe, window), fn(button) {
          button.visible
          && button.enabled
          && n.caption(button.title) == "Next >"
        })
      },
      90_000,
    )
  capture(ctx, vendor, "setup-bundled-jellyfin")
  n.close_window(ctx.probe, vendor)
  let cancelled = wait_button(ctx, child, "Yes", 30_000)
  string.contains(cancelled.title, "Jellyfin") |> should.be_true()
  n.click(ctx.probe, cancelled, "Yes")
  let recovery =
    wait_message(
      ctx,
      child,
      "Continue installing Video Puller without Jellyfin?",
      45_000,
    )
  capture(ctx, recovery, "setup-jellyfin-cancel-recovery")
  n.click(ctx.probe, recovery, "Yes")
  registrations(ctx.probe) |> should.equal([])
}

fn interactive(ctx: Setup, preview: Bool) -> Nil {
  let log =
    platform.join(
      ctx.captures,
      "setup-interactive-" <> system.unique() <> ".log",
    )
  let tasks = case preview {
    True -> "/TASKS="
    False -> "/TASKS=jellyfin"
  }
  let child =
    n.start(
      ctx.probe,
      ctx.installer,
      [
        "/SP-",
        "/NORESTART",
        "/DIR=" <> ctx.install,
        "/MEDIADIR=" <> ctx.media,
        "/PORT=" <> int.to_string(ctx.port),
        "/MINFREEGB=1",
        tasks,
        "/LOG=" <> log,
      ],
      ".",
      [],
    )
  system.protect(
    fn() {
      let outcome =
        system.attempt(fn() {
          let window = wait_button(ctx, child, "Next", 60_000)
          let window = case preview {
            True -> {
              n.children(ctx.probe, window)
              |> list.any(fn(control) {
                control.visible
                && string.contains(
                  control.title,
                  "Where should your videos go?",
                )
              })
              |> should.be_true()
              capture(ctx, window, "setup-video-folder")
              n.click(ctx.probe, window, "Next")
              n.wait_window(
                ctx.probe,
                [child.pid],
                fn(window) {
                  n.children(ctx.probe, window)
                  |> list.any(fn(control) {
                    control.visible && control.class_name == "TNewCheckListBox"
                  })
                },
                30_000,
              )
            }
            False -> window
          }
          n.click(ctx.probe, window, "Next")
          let window = wait_button(ctx, child, "Install", 30_000)
          capture(ctx, window, case preview {
            True -> "setup-ready"
            False -> "setup-update-ready"
          })
          case preview {
            True -> {
              n.click(ctx.probe, window, "Cancel")
              let confirmation = wait_button(ctx, child, "Yes", 30_000)
              n.click(ctx.probe, confirmation, "Yes")
              let _ = n.wait(ctx.probe, child, 30_000)
              c.exists(platform.join(ctx.install, "installation.json"))
              |> should.be_false()
            }
            False -> {
              registrations(ctx.probe) |> should.equal([])
              n.click(ctx.probe, window, "Install")
              cancel_jellyfin(ctx, child)
              let window = wait_button(ctx, child, "Finish", 600_000)
              capture(ctx, window, "setup-finished")
              n.click(ctx.probe, window, "Finish")
              n.wait(ctx.probe, child, 30_000).code |> should.equal(0)
              wait_health(ctx)
            }
          }
        })
      case outcome {
        Ok(_) -> Nil
        Error(error) -> {
          let _ =
            system.attempt(fn() {
              c.capture_owned(
                ctx.probe,
                child.pid,
                ctx.captures,
                "interactive-failure",
              )
            })
          panic as error
        }
      }
    },
    fn() { stop_child(ctx, child) },
  )
}

fn full_lifecycle(ctx: Setup) -> Nil {
  c.exists(ctx.menu) |> should.be_false()
  c.exists(ctx.startup) |> should.be_false()
  interactive(ctx, True)
  run_setup(ctx, [
    "/MEDIADIR=" <> ctx.media,
    "/PORT=" <> int.to_string(ctx.port),
    "/MINFREEGB=1",
    "/TASKS=startup",
  ])
  list.each(
    [platform.join(ctx.install, "VideoPuller.exe"), ctx.menu, ctx.startup],
    fn(path) { c.exists(path) |> should.be_true() },
  )
  let config_path = platform.join(ctx.state, "windows-config.json")
  let original = c.json_file(config_path)
  n.canonical_path(ctx.probe, c.string_field(original, "media_directory"))
  |> should.equal(n.canonical_path(ctx.probe, ctx.media))
  c.int_field(original, "port") |> should.equal(ctx.port)
  c.decode(original, decode.at(["jellyfin", "delete_watched"], decode.bool))
  |> should.be_false()
  let channels = platform.join(ctx.state, "ytdl-sub/channels.txt")
  c.write(channels, "# My subscription list stays here\n")
  let media_file = platform.join(ctx.media, "library/keep-this-file.txt")
  c.write(media_file, "Downloaded media must survive")
  let backup = platform.join(ctx.install, "backups/keep-this-backup.txt")
  c.write(backup, "Preserved backup")
  let child = start(ctx)
  c.settings(ctx.url, [
    #("poll_interval_minutes", "93"),
    #("workers", "1"),
    #("days", "0"),
  ])
  run_setup(ctx, ["/TASKS="])
  stopped_by_setup(ctx, child)
  c.json_file(config_path) |> should.equal(original)
  c.exists(ctx.startup) |> should.be_false()
  let database = platform.join(ctx.state, "video_eater.db")
  c.query_int(
    database,
    "SELECT poll_interval_minutes FROM subscription_config WHERE id=1",
  )
  |> should.equal(93)
  let child = start(ctx)
  uninstall(ctx)
  stopped_by_setup(ctx, child)
  list.each([database, backup], fn(path) { c.exists(path) |> should.be_true() })
  c.read(media_file) |> should.equal("Downloaded media must survive")
  c.read(channels) |> should.equal("# My subscription list stays here\n")
  interactive(ctx, False)
  c.json_file(config_path) |> should.equal(original)
  uninstall(ctx)
}

fn vendor_wizard(ctx: Setup) -> Nil {
  let installer =
    platform.join(
      platform.dirname(ctx.installer),
      "setup-dependencies/Jellyfin-Setup.exe",
    )
  let lock = c.json_file("deploy/windows/setup-dependencies.lock.json")
  let expected =
    c.decode(
      lock,
      decode.at(["artifacts", "jellyfin", "sha256"], decode.string),
    )
  system.sha256(installer) |> should.equal(Ok(expected))
  registrations(ctx.probe) |> should.equal([])
  let child = n.start(ctx.probe, installer, [], ".", [])
  system.protect(
    fn() {
      let window = wait_button(ctx, child, "Next >", 45_000)
      string.contains(window.title, "Jellyfin") |> should.be_true()
      capture(ctx, window, "jellyfin-official-wizard")
      n.close_window(ctx.probe, window)
      let confirmation = wait_button(ctx, child, "Yes", 30_000)
      n.click(ctx.probe, confirmation, "Yes")
      let _ = n.wait(ctx.probe, child, 30_000)
      registrations(ctx.probe) |> should.equal([])
    },
    fn() { stop_child(ctx, child) },
  )
}
