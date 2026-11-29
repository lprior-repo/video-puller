import acceptance/support/runner
import acceptance/windows/common as c
import acceptance/windows/native as n
import acceptance/windows/process_tree
import acceptance/windows/runtime
import envoy
import gleam/bytes_tree
import gleam/erlang/process as beam
import gleam/http/response
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None}
import gleam/result
import gleam/string
import gleeunit/should
import infra/platform
import mist
import simplifile
import tooling/system

pub type Desktop {
  Desktop(
    installation: runtime.Installation,
    capture: String,
    executable: String,
  )
}

type WatchedProcess {
  WatchedProcess(handle: Int, identity: n.ProcessIdentity)
}

pub fn main() -> Nil {
  runner.run([
    #(
      "desktop controls, singleton aliases, subscriptions cancel and Quit",
      fn() { with_desktop("controls", controls) },
    ),
    #("desktop crash contains descendants and restart recovers", fn() {
      with_desktop("crash", crash)
    }),
    #("foreign healthy server is rejected and preserved", fn() {
      with_desktop("foreign", foreign_server)
    }),
    #("subscriptions export protects private files and recovers", fn() {
      with_desktop("save-recovery", save_recovery)
    }),
    #("replacement No preserves bytes and Yes writes exported list", fn() {
      with_desktop("replace", replace_copy)
    }),
    #("Quit cancels replacement without writing", fn() {
      with_desktop("quit-replace", quit_replacement)
    }),
  ])
}

fn with_desktop(name: String, scenario: fn(Desktop) -> Nil) -> Nil {
  runtime.with_installation(fn(installation) {
    runtime.install(installation)
    let capture_root =
      envoy.get("VIDEO_PULLER_DESKTOP_CAPTURE_DIR")
      |> result.unwrap(platform.join(installation.root, "captures"))
    let capture = platform.join(capture_root, name)
    c.directory(capture)
    let desktop =
      Desktop(
        installation,
        capture,
        platform.join(installation.install, "VideoPuller.exe"),
      )
    system.protect(fn() { scenario(desktop) }, fn() {
      let _ =
        system.attempt(fn() {
          c.capture_owned(
            installation.probe,
            n.pid(installation.probe),
            capture,
            "teardown",
          )
        })
      let _ =
        system.attempt(fn() {
          n.run(
            installation.probe,
            desktop.executable,
            ["--quit"],
            ".",
            [],
            55_000,
          )
          |> c.check_output
        })
      let log = platform.join(installation.state, "logs/desktop.log")
      case c.exists(log) {
        True -> {
          let _ =
            simplifile.copy_file(log, platform.join(capture, "desktop.log"))
          Nil
        }
        False -> Nil
      }
    })
  })
}

fn launch(desktop: Desktop) -> n.Child {
  n.start(
    desktop.installation.probe,
    desktop.executable,
    ["--background", "--capture-ui", desktop.capture],
    ".",
    [],
  )
}

fn wait_ready(desktop: Desktop, child: n.Child) -> n.Window {
  let ctx = desktop.installation
  c.eventually("Desktop did not report healthy owned server", 100_000, fn() {
    let assert None = n.poll(ctx.probe, child)
      as string.inspect(n.output(ctx.probe, child))
    let assert False = c.exists(platform.join(desktop.capture, "error.png"))
    c.exists(platform.join(desktop.capture, "ready.png")) && c.health(ctx.url)
  })
  let assert Ok(health) = c.get_json(ctx.url <> "/health")
  c.bool_field(health, "auto_download_enabled") |> should.be_false()
  n.wait_window(
    ctx.probe,
    [child.pid],
    fn(window) { window.title == "Video Puller" },
    30_000,
  )
}

fn capture_descendants(
  desktop: Desktop,
  child: n.Child,
) -> List(WatchedProcess) {
  let probe = desktop.installation.probe
  let tree = n.descendant_processes(probe, [child.pid])
  let handles =
    tree
    |> list.filter(fn(entry) { entry.pid != child.pid })
    |> list.filter_map(fn(entry) {
      let handle = n.open_process(probe, entry.pid)
      case handle {
        0 -> Error(Nil)
        _ ->
          case n.wait_handle(probe, handle, 0) {
            258 -> {
              let identity = n.process_identity(probe, handle)
              let assert True =
                identity.pid == entry.pid && identity.created == entry.created
                as {
                  "Process identity changed during capture: "
                  <> string.inspect(identity)
                }
              Ok(WatchedProcess(handle, identity))
            }
            _ -> {
              n.close_handle(probe, handle)
              Error(Nil)
            }
          }
      }
    })
  c.write(
    platform.join(
      desktop.capture,
      "descendants-" <> int.to_string(child.pid) <> ".json",
    ),
    json.to_string(
      json.object([
        #("recorded_at", json.string(system.utc_timestamp())),
        #("desktop_pid", json.int(child.pid)),
        #("tree", json.array(tree, process_entry_json)),
        #(
          "watched",
          json.array(handles, fn(watched) {
            json.object([
              #("handle", json.int(watched.handle)),
              #("identity", process_identity_json(watched.identity)),
            ])
          }),
        ),
      ]),
    ),
  )
  let assert True = list.length(handles) >= 4
    as "Expected contained helper, PowerShell and Erlang descendants"
  handles
}

fn stopped(desktop: Desktop, handles: List(WatchedProcess)) -> Nil {
  let probe = desktop.installation.probe
  list.each(handles, fn(watched) {
    let status = n.wait_handle(probe, watched.handle, 15_000)
    case status {
      0 -> Nil
      _ -> {
        let _ =
          system.attempt(fn() {
            c.write(
              platform.join(
                desktop.capture,
                "survivor-" <> int.to_string(watched.identity.pid) <> ".json",
              ),
              json.to_string(
                json.object([
                  #("recorded_at", json.string(system.utc_timestamp())),
                  #("failed_handle", json.int(watched.handle)),
                  #("wait_status", json.int(status)),
                  #(
                    "watched",
                    json.array(handles, fn(other) {
                      json.object([
                        #("handle", json.int(other.handle)),
                        #("captured", process_identity_json(other.identity)),
                        #(
                          "current",
                          process_identity_json(n.process_identity(
                            probe,
                            other.handle,
                          )),
                        ),
                      ])
                    }),
                  ),
                ]),
              ),
            )
          })
        let assert 0 = status
          as {
            "Captured process did not stop: PID "
            <> int.to_string(watched.identity.pid)
            <> " "
            <> string.inspect(watched.identity.image)
          }
        Nil
      }
    }
  })
}

fn process_entry_json(entry: process_tree.Entry) -> json.Json {
  json.object([
    #("pid", json.int(entry.pid)),
    #("parent", json.int(entry.parent)),
    #("image", json.string(entry.image)),
    #("created", json.nullable(entry.created, json.int)),
    #("error", json.string(entry.error)),
  ])
}

fn process_identity_json(identity: n.ProcessIdentity) -> json.Json {
  json.object([
    #("pid", json.int(identity.pid)),
    #("parent", json.nullable(identity.parent, json.int)),
    #("image", json.nullable(identity.image, json.string)),
    #("created", json.nullable(identity.created, json.int)),
    #("status", json.int(identity.status)),
    #("error", json.string(identity.error)),
  ])
}

fn quit(desktop: Desktop, child: n.Child) -> Nil {
  let probe = desktop.installation.probe
  n.run(probe, desktop.executable, ["--quit"], ".", [], 55_000)
  |> c.check_output
  let _ = n.wait(probe, child, 10_000)
  Nil
}

fn control_enabled(probe: n.Probe, panel: n.Window, title: String) -> Bool {
  n.children(probe, panel) |> list.any(fn(c) { c.title == title && c.enabled })
}

fn wait_control(desktop: Desktop, panel: n.Window, title: String) -> Nil {
  c.eventually("Desktop did not enable " <> title, 30_000, fn() {
    control_enabled(desktop.installation.probe, panel, title)
  })
}

fn stop_server(desktop: Desktop, panel: n.Window) -> Nil {
  n.click(desktop.installation.probe, panel, "Stop")
  c.eventually("Stop did not stop the server", 45_000, fn() {
    c.exists(platform.join(desktop.capture, "stopped.png"))
    && !c.health(desktop.installation.url)
  })
}

fn subscriptions_dialog(
  desktop: Desktop,
  child: n.Child,
  panel: n.Window,
) -> n.Window {
  n.click(desktop.installation.probe, panel, "Subscriptions file…")
  n.wait_window(
    desktop.installation.probe,
    [child.pid],
    fn(w) { w.title == "Save your subscriptions file" },
    30_000,
  )
}

fn replacement(
  desktop: Desktop,
  child: n.Child,
  panel: n.Window,
  dialog: n.Window,
  path: String,
  name: String,
) -> n.Window {
  let probe = desktop.installation.probe
  c.exists(path) |> should.be_true()
  n.set_file_name(probe, dialog, path)
  n.capture(
    probe,
    dialog,
    platform.join(desktop.capture, name <> "-save-dialog.png"),
  )
  n.click(probe, dialog, "Save")
  let prompt =
    n.wait_window(
      probe,
      [child.pid],
      fn(window) {
        window.class_name == "#32770"
        && window.title == "Replace subscriptions file?"
        && n.owned_by(probe, window, panel)
        && list.all([6, 7], fn(id) {
          n.children(probe, window)
          |> list.any(fn(button) {
            button.visible && button.enabled && button.control_id == id
          })
        })
      },
      30_000,
    )
  n.windows(probe, [child.pid])
  |> list.any(fn(w) { w.handle == dialog.handle })
  |> should.be_false()
  c.capture_owned(probe, child.pid, desktop.capture, name)
  n.capture(
    probe,
    prompt,
    platform.join(desktop.capture, name <> "-prompt.png"),
  )
  prompt
}

fn save_copy(
  desktop: Desktop,
  child: n.Child,
  panel: n.Window,
  path: String,
  name: String,
  replace: Bool,
) -> Nil {
  let probe = desktop.installation.probe
  let expected =
    c.get_text(desktop.installation.url <> "/subscriptions/export.txt")
  let dialog = subscriptions_dialog(desktop, child, panel)
  case replace {
    True -> {
      let original = c.read(path)
      let confirmation =
        replacement(desktop, child, panel, dialog, path, name <> "-replace")
      c.read(path) |> should.equal(original)
      n.invoke(probe, confirmation, "Yes")
      c.eventually("Replacement confirmation did not close", 10_000, fn() {
        !n.exists(probe, confirmation)
      })
    }
    False -> {
      n.set_file_name(probe, dialog, path)
      n.capture(
        probe,
        dialog,
        platform.join(desktop.capture, name <> "-save-dialog.png"),
      )
      n.click(probe, dialog, "Save")
    }
  }
  let instructions =
    n.wait_window(
      probe,
      [child.pid],
      fn(w) { w.title == "Your subscriptions file" },
      30_000,
    )
  n.children(probe, instructions)
  |> list.any(fn(w) { string.contains(w.title, "Import subscriptions.txt") })
  |> should.be_true()
  n.capture(
    probe,
    instructions,
    platform.join(desktop.capture, name <> "-instructions.png"),
  )
  let notepad =
    n.wait_window(
      probe,
      [child.pid],
      fn(w) { string.lowercase(w.class_name) == "notepad" },
      30_000,
    )
  system.protect(
    fn() {
      n.capture(
        probe,
        notepad,
        platform.join(desktop.capture, name <> "-notepad.png"),
      )
      let filename = platform.basename(path)
      let stem = string.drop_end(filename, 4)
      list.contains(
        [filename <> " - Notepad", stem <> " - Notepad"],
        notepad.title,
      )
      |> should.be_true()
      c.read(path) |> should.equal(expected)
      let assert [editor] =
        n.children(probe, notepad)
        |> list.filter(fn(w) {
          w.visible && string.lowercase(w.class_name) == "edit"
        })
      c.eventually("Notepad did not show the exact UTF-8 export", 10_000, fn() {
        string.replace(n.read_text(probe, editor), "\r\n", "\n")
        == string.replace(expected, "\r\n", "\n")
      })
      n.invoke(probe, instructions, "OK")
      c.eventually("Instructions did not close", 10_000, fn() {
        !n.exists(probe, instructions)
      })
    },
    fn() {
      case n.exists(probe, notepad) {
        True -> n.close_window(probe, notepad)
        False -> Nil
      }
      c.eventually("The test Notepad window did not close", 10_000, fn() {
        !n.exists(probe, notepad)
      })
    },
  )
  wait_control(desktop, panel, "Stop")
}

fn desired(desktop: Desktop) -> String {
  platform.join(desktop.installation.state, "ytdl-sub/desired-channels.txt")
}

fn copies(desktop: Desktop) -> String {
  let path = platform.join(desktop.installation.root, "Editable copies")
  c.directory(path)
  path
}

fn controls(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let child = launch(desktop)
  let panel = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  let short = n.short_path(ctx.probe, ctx.install)
  n.run(
    ctx.probe,
    desktop.executable,
    ["--background", "--install-root", short],
    ".",
    [],
    10_000,
  )
  |> c.check_output
  n.poll(ctx.probe, child) |> should.equal(None)
  list.each(["run/desktop", "run/server"], fn(path) {
    c.names(platform.join(ctx.state, path))
    |> list.filter(string.ends_with(_, ".winjob"))
    |> list.length
    |> should.equal(1)
  })
  stop_server(desktop, panel)
  stopped(desktop, handles)
  n.poll(ctx.probe, child) |> should.equal(None)
  c.delete(platform.join(desktop.capture, "ready.png"))
  n.click(ctx.probe, panel, "Start")
  let panel = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  let saved = "Saved channel = https://www.youtube.com/@saved-channel\n"
  c.write(desired(desktop), saved)
  let dialog = subscriptions_dialog(desktop, child, panel)
  n.capture(
    ctx.probe,
    dialog,
    platform.join(desktop.capture, "subscriptions-save-dialog.png"),
  )
  c.get_text(ctx.url <> "/subscriptions/export.txt")
  |> string.contains(string.trim(saved))
  |> should.be_true()
  n.close_window(ctx.probe, dialog)
  wait_control(desktop, panel, "Stop")
  c.read(desired(desktop)) |> should.equal(saved)
  quit(desktop, child)
  stopped(desktop, handles)
  c.health(ctx.url) |> should.be_false()
}

fn crash(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let child = launch(desktop)
  let _ = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  n.kill(ctx.probe, child)
  let _ = n.wait(ctx.probe, child, 10_000)
  stopped(desktop, handles)
  c.eventually("Server survived desktop crash", 30_000, fn() {
    !c.health(ctx.url)
  })
  let restarted =
    Desktop(..desktop, capture: platform.join(desktop.capture, "restarted"))
  c.directory(restarted.capture)
  let child = launch(restarted)
  let _ = wait_ready(restarted, child)
  let handles = capture_descendants(restarted, child)
  quit(restarted, child)
  stopped(restarted, handles)
}

fn save_recovery(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let child = launch(desktop)
  let panel = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  let saved = "Saved Québec 漢字 = https://www.youtube.com/@saved-channel\n"
  c.write(desired(desktop), saved)
  let path = platform.join(copies(desktop), "subscriptions Québec 漢字.txt")
  save_copy(desktop, child, panel, path, "saved", False)
  c.read(path) |> string.contains(string.trim(saved)) |> should.be_true()
  c.read(desired(desktop)) |> should.equal(saved)
  c.delete(desired(desktop))
  stop_server(desktop, panel)
  stopped(desktop, handles)
  let dialog = subscriptions_dialog(desktop, child, panel)
  let handles = capture_descendants(desktop, child)
  let protected = platform.join(ctx.state, "ytdl-sub/channels.txt")
  let original = c.read(protected)
  n.set_file_name(ctx.probe, dialog, protected)
  n.capture(
    ctx.probe,
    dialog,
    platform.join(desktop.capture, "private-path-save-dialog.png"),
  )
  n.click(ctx.probe, dialog, "Save")
  c.eventually(
    "Private path rejection did not leave usable controls",
    30_000,
    fn() {
      let controls = n.children(ctx.probe, panel)
      list.any(controls, fn(w) {
        string.contains(w.title, "Ready")
        && string.contains(w.title, "file not saved")
      })
      && list.any(controls, fn(w) {
        string.contains(w.title, "Choose a folder such as Documents")
      })
      && list.all(
        ["Stop", "Open Video Puller", "Subscriptions file…"],
        fn(title) { control_enabled(ctx.probe, panel, title) },
      )
    },
  )
  c.read(protected) |> should.equal(original)
  n.windows(ctx.probe, [child.pid])
  |> list.any(fn(w) { w.title == "Replace subscriptions file?" })
  |> should.be_false()
  c.health(ctx.url) |> should.be_true()
  c.exists(platform.join(desktop.capture, "error.png")) |> should.be_false()
  n.capture(
    ctx.probe,
    panel,
    platform.join(desktop.capture, "private-path-rejected.png"),
  )
  c.write(desired(desktop), saved)
  let recovered = platform.join(copies(desktop), "subscriptions recovered.txt")
  save_copy(desktop, child, panel, recovered, "recovered", False)
  c.read(recovered) |> should.equal(c.read(path))
  c.read(protected) |> should.equal(original)
  quit(desktop, child)
  stopped(desktop, handles)
}

fn replace_copy(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let child = launch(desktop)
  let panel = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  c.write(
    desired(desktop),
    "Saved Québec 漢字 = https://www.youtube.com/@saved-channel\n",
  )
  let path = platform.join(copies(desktop), "confirm replacement Québec 漢字.txt")
  let original = "Keep this existing editable copy unless I choose Yes.\n"
  c.write(path, original)
  let dialog = subscriptions_dialog(desktop, child, panel)
  let confirmation =
    replacement(desktop, child, panel, dialog, path, "overwrite-no")
  c.read(path) |> should.equal(original)
  n.invoke(ctx.probe, confirmation, "No")
  c.eventually("No did not dismiss replacement prompt", 10_000, fn() {
    !n.exists(ctx.probe, confirmation)
  })
  wait_control(desktop, panel, "Stop")
  c.read(path) |> should.equal(original)
  c.health(ctx.url) |> should.be_true()
  n.windows(ctx.probe, n.descendants(ctx.probe, [child.pid]))
  |> list.any(fn(w) { string.lowercase(w.class_name) == "notepad" })
  |> should.be_false()
  save_copy(desktop, child, panel, path, "overwrite-yes", True)
  let assert True = c.read(path) != original
  quit(desktop, child)
  stopped(desktop, handles)
}

fn quit_replacement(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let child = launch(desktop)
  let panel = wait_ready(desktop, child)
  let handles = capture_descendants(desktop, child)
  let path = platform.join(copies(desktop), "keep existing Québec 漢字.txt")
  let original = "Keep this existing editable copy unchanged. Québec 漢字\n"
  c.write(path, original)
  let dialog = subscriptions_dialog(desktop, child, panel)
  let confirmation =
    replacement(desktop, child, panel, dialog, path, "quit-overwrite")
  quit(desktop, child)
  n.exists(ctx.probe, confirmation) |> should.be_false()
  n.exists(ctx.probe, dialog) |> should.be_false()
  c.read(path) |> should.equal(original)
  stopped(desktop, handles)
  c.health(ctx.url) |> should.be_false()
}

fn foreign_server(desktop: Desktop) -> Nil {
  let ctx = desktop.installation
  let body =
    bytes_tree.from_string("{\"status\":\"ok\",\"database\":\"connected\"}")
  let assert Ok(server) =
    mist.new(fn(_) { response.new(200) |> response.set_body(mist.Bytes(body)) })
    |> mist.bind("127.0.0.1")
    |> mist.port(ctx.port)
    |> mist.start
  beam.unlink(server.pid)
  system.protect(
    fn() {
      let child = launch(desktop)
      c.eventually(
        "Foreign app was accepted as this installation",
        30_000,
        fn() { c.exists(platform.join(desktop.capture, "error.png")) },
      )
      c.exists(platform.join(desktop.capture, "ready.png")) |> should.be_false()
      c.read(platform.join(ctx.state, "logs/desktop.log"))
      |> string.contains("Another app is using")
      |> should.be_true()
      c.names(platform.join(ctx.state, "run/server"))
      |> list.filter(string.ends_with(_, ".winjob"))
      |> should.equal([])
      quit(desktop, child)
      let assert Ok(health) = c.get_json(ctx.url <> "/health")
      c.string_field(health, "status") |> should.equal("ok")
      c.string_field(health, "database") |> should.equal("connected")
    },
    fn() { beam.kill(server.pid) },
  )
}
