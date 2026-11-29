import acceptance/support/driver
import acceptance/windows/process_tree
import envoy
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/option.{type Option}
import gleam/string
import gleeunit/should
import infra/platform
import tooling/system

pub type Probe =
  driver.Driver

pub type Child {
  Child(id: Int, pid: Int)
}

pub type ProcessIdentity {
  ProcessIdentity(
    pid: Int,
    parent: Option(Int),
    image: Option(String),
    created: Option(Int),
    status: Int,
    error: String,
  )
}

pub type Output {
  Output(code: Int, stdout: String, stderr: String)
}

pub type Window {
  Window(
    handle: Int,
    pid: Int,
    title: String,
    class_name: String,
    visible: Bool,
    enabled: Bool,
    control_id: Int,
    owner_handle: Int,
    parent_handle: Int,
  )
}

pub fn start_probe() -> Probe {
  let assert Ok(executable) = envoy.get("VP_ACCEPTANCE_NATIVE_PROBE")
  let assert Ok(probe) = driver.start(executable, [], ".")
  probe
}

pub fn stop_probe(probe: Probe) -> Nil {
  system.protect(
    fn() {
      decoded(probe, "dispose", [], decode.bool, 60_000) |> should.be_true()
    },
    fn() { driver.stop(probe) },
  )
}

pub fn call(
  probe: Probe,
  op: String,
  fields: List(#(String, json.Json)),
  timeout: Int,
) -> Dynamic {
  let assert Ok(reply) =
    driver.call(
      probe,
      json.object([#("op", json.string(op)), ..fields]),
      timeout,
    )
  let assert Ok(True) = decode.run(reply, decode.at(["ok"], decode.bool))
    as string.inspect(reply)
  let assert Ok(value) = decode.run(reply, decode.at(["value"], decode.dynamic))
  value
}

fn decoded(
  probe: Probe,
  op: String,
  fields: List(#(String, json.Json)),
  decoder: decode.Decoder(a),
  timeout: Int,
) -> a {
  let assert Ok(value) = decode.run(call(probe, op, fields, timeout), decoder)
  value
}

pub fn start(
  probe: Probe,
  executable: String,
  arguments: List(String),
  cwd: String,
  environment: List(#(String, String)),
) -> Child {
  start_with_unset(probe, executable, arguments, cwd, environment, [])
}

pub fn start_with_unset(
  probe: Probe,
  executable: String,
  arguments: List(String),
  cwd: String,
  environment: List(#(String, String)),
  unset: List(String),
) -> Child {
  let decoder = {
    use id <- decode.field("id", decode.int)
    use pid <- decode.field("pid", decode.int)
    decode.success(Child(id, pid))
  }
  decoded(
    probe,
    "process_start",
    [
      #("executable", json.string(executable)),
      #("arguments", json.array(arguments, json.string)),
      #("cwd", json.string(cwd)),
      #("unset_environment", json.array(unset, json.string)),
      #(
        "environment",
        json.object(
          list.map(environment, fn(pair) { #(pair.0, json.string(pair.1)) }),
        ),
      ),
    ],
    decoder,
    15_000,
  )
}

pub fn pid(probe: Probe) -> Int {
  decoded(probe, "pid", [], decode.int, 5000)
}

fn child_id(child: Child) -> List(#(String, json.Json)) {
  [#("id", json.int(child.id))]
}

pub fn write(probe: Probe, child: Child, bytes: BitArray) -> Nil {
  decoded(
    probe,
    "process_write",
    [#("base64", json.string(base64(bytes))), ..child_id(child)],
    decode.bool,
    5000,
  )
  |> should.be_true()
}

@external(erlang, "base64", "encode")
fn base64(bytes: BitArray) -> String

pub fn close_input(probe: Probe, child: Child) -> Nil {
  action(probe, "process_close_input", child)
}

pub fn kill(probe: Probe, child: Child) -> Nil {
  action(probe, "process_kill", child)
}

pub fn release(probe: Probe, child: Child) -> Nil {
  action(probe, "process_release", child)
}

fn action(probe: Probe, op: String, child: Child) -> Nil {
  decoded(probe, op, child_id(child), decode.bool, 20_000) |> should.be_true()
}

pub fn poll(probe: Probe, child: Child) -> Option(Int) {
  decoded(
    probe,
    "process_poll",
    child_id(child),
    decode.optional(decode.int),
    5000,
  )
}

pub fn output(probe: Probe, child: Child) -> #(String, String) {
  let decoder = {
    use stdout <- decode.field("stdout", decode.string)
    use stderr <- decode.field("stderr", decode.string)
    decode.success(#(stdout, stderr))
  }
  decoded(probe, "process_output", child_id(child), decoder, 5000)
}

pub fn wait(probe: Probe, child: Child, timeout: Int) -> Output {
  let decoder = {
    use code <- decode.field("code", decode.int)
    use stdout <- decode.field("stdout", decode.string)
    use stderr <- decode.field("stderr", decode.string)
    decode.success(Output(code, stdout, stderr))
  }
  decoded(
    probe,
    "process_wait",
    [#("timeout", json.int(timeout)), ..child_id(child)],
    decoder,
    timeout + 5000,
  )
}

pub fn line(probe: Probe, child: Child, timeout: Int) -> String {
  decoded(
    probe,
    "process_line",
    [#("timeout", json.int(timeout)), ..child_id(child)],
    decode.string,
    timeout + 5000,
  )
}

pub fn run(
  probe: Probe,
  executable: String,
  arguments: List(String),
  cwd: String,
  environment: List(#(String, String)),
  timeout: Int,
) -> Output {
  let child = start(probe, executable, arguments, cwd, environment)
  close_input(probe, child)
  let output = wait(probe, child, timeout)
  release(probe, child)
  output
}

pub fn checked(
  probe: Probe,
  executable: String,
  arguments: List(String),
  timeout: Int,
) -> String {
  let output = run(probe, executable, arguments, ".", [], timeout)
  let assert True = output.code == 0 as { output.stdout <> output.stderr }
  output.stdout
}

fn window_decoder() -> decode.Decoder(Window) {
  use handle <- decode.field("handle", decode.int)
  use pid <- decode.field("pid", decode.int)
  use title <- decode.field("title", decode.string)
  use class_name <- decode.field("class_name", decode.string)
  use visible <- decode.field("visible", decode.bool)
  use enabled <- decode.field("enabled", decode.bool)
  use control_id <- decode.field("control_id", decode.int)
  use owner_handle <- decode.field("owner_handle", decode.int)
  use parent_handle <- decode.field("parent_handle", decode.int)
  decode.success(Window(
    handle,
    pid,
    title,
    class_name,
    visible,
    enabled,
    control_id,
    owner_handle,
    parent_handle,
  ))
}

fn window_fields(window: Window) -> List(#(String, json.Json)) {
  [#("handle", json.int(window.handle)), #("pid", json.int(window.pid))]
}

pub fn windows(probe: Probe, pids: List(Int)) -> List(Window) {
  decoded(
    probe,
    "windows",
    [#("pids", json.array(pids, json.int))],
    decode.list(window_decoder()),
    5000,
  )
}

pub fn children(probe: Probe, window: Window) -> List(Window) {
  decoded(
    probe,
    "children",
    window_fields(window),
    decode.list(window_decoder()),
    5000,
  )
}

pub fn exists(probe: Probe, window: Window) -> Bool {
  decoded(probe, "exists", window_fields(window), decode.bool, 5000)
}

pub fn describe(probe: Probe, handle: Int, pid: Int) -> Window {
  decoded(
    probe,
    "describe",
    [#("handle", json.int(handle)), #("pid", json.int(pid))],
    window_decoder(),
    5000,
  )
}

pub fn descendants(probe: Probe, roots: List(Int)) -> List(Int) {
  descendant_processes(probe, roots) |> list.map(fn(entry) { entry.pid })
}

pub fn descendant_processes(
  probe: Probe,
  roots: List(Int),
) -> List(process_tree.Entry) {
  read_process_tree(probe, roots, 3)
}

fn read_process_tree(
  probe: Probe,
  roots: List(Int),
  attempts: Int,
) -> List(process_tree.Entry) {
  let decoder = {
    use pid <- decode.field("pid", decode.int)
    use parent <- decode.field("parent", decode.int)
    use image <- decode.field("image", decode.string)
    use created <- decode.field("created", decode.optional(decode.int))
    use error <- decode.field("error", decode.string)
    decode.success(process_tree.Entry(pid, parent, image, created, error))
  }
  let entries = decoded(probe, "processes", [], decode.list(decoder), 5000)
  case process_tree.descendants(entries, roots) {
    Ok(found) -> found
    Error(_) if attempts > 1 -> {
      system.sleep(100)
      read_process_tree(probe, roots, attempts - 1)
    }
    Error(message) -> panic as message
  }
}

pub fn owned_by(probe: Probe, window: Window, owner: Window) -> Bool {
  window.pid == owner.pid
  && exists(probe, window)
  && exists(probe, owner)
  && owned_loop(probe, window, owner, 32)
}

fn owned_loop(
  probe: Probe,
  current: Window,
  owner: Window,
  remaining: Int,
) -> Bool {
  case current.owner_handle, remaining {
    0, _ | _, 0 -> False
    handle, _ if handle == owner.handle -> True
    handle, _ ->
      owned_loop(
        probe,
        describe(probe, handle, owner.pid),
        owner,
        remaining - 1,
      )
  }
}

pub fn wait_window(
  probe: Probe,
  roots: List(Int),
  predicate: fn(Window) -> Bool,
  timeout: Int,
) -> Window {
  wait_window_loop(probe, roots, predicate, system.monotonic_ms() + timeout)
}

fn wait_window_loop(
  probe: Probe,
  roots: List(Int),
  predicate: fn(Window) -> Bool,
  deadline: Int,
) -> Window {
  let observed = windows(probe, descendants(probe, roots))
  case list.find(observed, predicate) {
    Ok(window) -> window
    Error(_) -> {
      let assert True = system.monotonic_ms() < deadline
        as { "Expected window did not appear: " <> string.inspect(observed) }
      system.sleep(100)
      wait_window_loop(probe, roots, predicate, deadline)
    }
  }
}

pub fn caption(value: String) -> String {
  value
  |> string.replace("&", "")
  |> string.split(" ")
  |> list.filter(fn(v) { v != "" })
  |> string.join(" ")
}

pub fn button(probe: Probe, window: Window, name: String) -> Window {
  let matching =
    children(probe, window)
    |> list.filter(fn(c) {
      c.visible && c.enabled && caption(c.title) == caption(name)
    })
  let assert [found] = matching
    as {
      "Expected one enabled button " <> name <> ": " <> string.inspect(matching)
    }
  found
}

pub fn click(probe: Probe, window: Window, name: String) -> Nil {
  post(probe, button(probe, window, name), 0x00F5, 0, 0)
}

pub fn invoke(probe: Probe, dialog: Window, name: String) -> Nil {
  let assert True =
    dialog.class_name == "#32770" && dialog.visible && dialog.enabled
  let button = button(probe, dialog, name)
  let assert True =
    string.lowercase(button.class_name) == "button"
    && button.parent_handle == dialog.handle
  let assert True = button.control_id > 0 && button.control_id <= 65_535
  post(probe, dialog, 0x0111, button.control_id, button.handle)
}

pub fn post(
  probe: Probe,
  window: Window,
  message: Int,
  wparam: Int,
  lparam: Int,
) -> Nil {
  decoded(
    probe,
    "post",
    [
      #("message", json.int(message)),
      #("wparam", json.int(wparam)),
      #("lparam", json.int(lparam)),
      ..window_fields(window)
    ],
    decode.bool,
    5000,
  )
  |> should.be_true()
}

pub fn close_window(probe: Probe, window: Window) -> Nil {
  post(probe, window, 0x0010, 0, 0)
}

fn send(
  probe: Probe,
  window: Window,
  message: Int,
  wparam: Int,
  lparam: Int,
) -> Nil {
  let _ =
    decoded(
      probe,
      "send",
      [
        #("message", json.int(message)),
        #("wparam", json.int(wparam)),
        #("lparam", json.int(lparam)),
        ..window_fields(window)
      ],
      decode.int,
      5000,
    )
  Nil
}

pub fn read_text(probe: Probe, window: Window) -> String {
  decoded(probe, "read_text", window_fields(window), decode.string, 5000)
}

pub fn set_file_name(probe: Probe, dialog: Window, path: String) -> Nil {
  // The native file chooser expects Windows paths, unlike filesystem APIs
  // that accept the forward-slash paths used inside the Gleam application.
  let path = platform.absolute_path(path) |> string.replace("/", "\\")
  let edits =
    children(probe, dialog)
    |> list.filter(fn(c) {
      c.visible && c.enabled && string.lowercase(c.class_name) == "edit"
    })
  let identified =
    list.filter(edits, fn(c) { list.contains([1001, 1152], c.control_id) })
  let assert [edit] = case identified {
    [_] -> identified
    _ -> edits
  }
  send(probe, edit, 0x00B1, 0, -1)
  let _ =
    decoded(
      probe,
      "send_text",
      [
        #("message", json.int(0x00C2)),
        #("wparam", json.int(1)),
        #("text", json.string(path)),
        ..window_fields(edit)
      ],
      decode.int,
      5000,
    )
  send(probe, edit, 0x00B7, 0, 0)
  read_text(probe, edit) |> should.equal(path)
}

pub fn capture(probe: Probe, window: Window, path: String) -> Nil {
  let _ =
    decoded(
      probe,
      "capture",
      [#("path", json.string(path)), ..window_fields(window)],
      decode.string,
      15_000,
    )
  Nil
}

pub fn open_process(probe: Probe, pid: Int) -> Int {
  decoded(probe, "open_process", [#("pid", json.int(pid))], decode.int, 5000)
}

pub fn process_identity(probe: Probe, handle: Int) -> ProcessIdentity {
  let decoder = {
    use pid <- decode.field("pid", decode.int)
    use parent <- decode.field("parent", decode.optional(decode.int))
    use image <- decode.field("image", decode.optional(decode.string))
    use created <- decode.field("created", decode.optional(decode.int))
    use status <- decode.field("status", decode.int)
    use error <- decode.field("error", decode.string)
    decode.success(ProcessIdentity(pid, parent, image, created, status, error))
  }
  decoded(
    probe,
    "process_identity",
    [#("handle", json.int(handle))],
    decoder,
    5000,
  )
}

pub fn wait_handle(probe: Probe, handle: Int, timeout: Int) -> Int {
  decoded(
    probe,
    "wait_handle",
    [#("handle", json.int(handle)), #("timeout", json.int(timeout))],
    decode.int,
    timeout + 5000,
  )
}

pub fn close_handle(probe: Probe, handle: Int) -> Nil {
  decoded(
    probe,
    "close_handle",
    [#("handle", json.int(handle))],
    decode.bool,
    5000,
  )
  |> should.be_true()
}

pub fn short_path(probe: Probe, path: String) -> String {
  decoded(
    probe,
    "short_path",
    [#("path", json.string(path))],
    decode.string,
    5000,
  )
}

pub fn canonical_path(probe: Probe, path: String) -> String {
  decoded(
    probe,
    "canonical_path",
    [#("path", json.string(path))],
    decode.string,
    5000,
  )
}

pub fn registry_value(
  probe: Probe,
  key: String,
  name: String,
  view: Int,
) -> Option(String) {
  decoded(
    probe,
    "registry_value",
    [
      #("key", json.string(key)),
      #("name", json.string(name)),
      #("view", json.int(view)),
    ],
    decode.optional(decode.string),
    5000,
  )
}
