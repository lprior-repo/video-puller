import acceptance/support/runner
import acceptance/windows/common as c
import acceptance/windows/native as n
import engine/shell
import envoy
import gleam/bit_array
import gleam/dynamic/decode
import gleam/erlang/process as beam
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None}
import gleam/string
import gleeunit/should
import infra/platform
import tooling/system

pub type Context {
  Context(
    probe: n.Probe,
    root: String,
    state: String,
    helper: String,
    fixture: String,
  )
}

pub fn main() -> Nil {
  runner.run([
    #("argument boundaries, Unicode and shell metacharacters", fn() {
      with_context(argument_boundaries)
    }),
    #("real exit survives early stdout closure", fn() {
      with_context(exit_after_close)
    }),
    #("stdin EOF terminates every generation", fn() {
      with_context(control_eof)
    }),
    #("verified stop waits for all descendants", fn() {
      with_context(verified_stop)
    }),
    #("host crash kills tree and reaps stale journal", fn() {
      with_context(host_crash)
    }),
    #("reaper preserves owner and rejects reused identity", fn() {
      with_context(owner_identity)
    }),
    #("stale host fingerprint preserves unrelated process", fn() {
      with_context(host_identity)
    }),
    #("owner death terminates host and complete tree", fn() {
      with_context(owner_death)
    }),
    #("invalid journal fails closed", fn() { with_context(invalid_journal) }),
    #("console mode accepts closed stdin", fn() { with_context(console_mode) }),
    #("argument frame rejects truncated and malformed payloads", fn() {
      with_context(invalid_frames)
    }),
    #("Erlang adapter consumes receipt and preserves output", fn() {
      with_context(erlang_adapter)
    }),
    #("Erlang worker death cannot orphan its tree", fn() {
      with_context(erlang_owner_death)
    }),
  ])
}

fn with_context(scenario: fn(Context) -> Nil) -> Nil {
  let assert Ok(root) = system.temp_directory("vp process ü ")
  let probe = n.start_probe()
  let ctx =
    Context(
      probe,
      root,
      platform.join(root, "state"),
      c.env("VIDEO_PULLER_PROCESS_HELPER"),
      c.env("VP_ACCEPTANCE_NATIVE_PROBE"),
    )
  system.protect(fn() { scenario(ctx) }, fn() {
    c.delete(platform.join(ctx.state, "invalid.winjob"))
    let _ =
      system.attempt(fn() {
        let _ = control(ctx, "stop-all", [])
        Nil
      })
    n.stop_probe(probe)
    let _ = system.remove_tree(root)
    Nil
  })
}

fn environment(ctx: Context) -> List(#(String, String)) {
  [
    #("VP_ACCEPTANCE_FIXTURE_MODULE", "acceptance@windows@process_fixture"),
    #("DATA_DIR", platform.join(ctx.root, "data")),
  ]
}

fn spawn_for(
  ctx: Context,
  owner: Int,
  arguments: List(String),
) -> #(n.Child, String) {
  let child =
    n.start(
      ctx.probe,
      ctx.helper,
      [
        "run",
        "--owner",
        int.to_string(owner),
        "--state",
        ctx.state,
        "--",
        ctx.fixture,
        ..arguments
      ],
      ".",
      environment(ctx),
    )
  let receipt = n.line(ctx.probe, child, 20_000)
  let assert ["VP_PROCESS_V1", identity] = string.split(receipt, " ")
  let assert True =
    string.length(identity) == 32
    && list.all(string.to_graphemes(identity), fn(c) {
      string.contains("0123456789abcdef", c)
    })
  #(child, identity)
}

fn spawn(ctx: Context, arguments: List(String)) -> #(n.Child, String) {
  spawn_for(ctx, n.pid(ctx.probe), arguments)
}

fn control(ctx: Context, command: String, arguments: List(String)) -> n.Output {
  n.run(
    ctx.probe,
    ctx.helper,
    [command, "--state", ctx.state, ..arguments],
    ".",
    [],
    35_000,
  )
}

fn checked_control(
  ctx: Context,
  command: String,
  arguments: List(String),
) -> n.Output {
  let output = control(ctx, command, arguments)
  c.check_output(output)
  output
}

fn tree(ctx: Context) -> #(n.Child, String, List(Int)) {
  let #(child, identity) = spawn(ctx, ["tree", ctx.root])
  n.line(ctx.probe, child, 20_000) |> should.equal("ready")
  #(child, identity, capture_tree(ctx))
}

fn capture_tree(ctx: Context) -> List(Int) {
  list.map(["tree", "middle", "leaf"], fn(name) {
    let path = platform.join(ctx.root, name <> ".pid")
    c.eventually("Fixture tree did not become ready", 20_000, fn() {
      c.exists(path) && string.trim(c.read(path)) != ""
    })
    let assert Ok(pid) = int.parse(string.trim(c.read(path)))
    let handle = n.open_process(ctx.probe, pid)
    let assert True = handle > 0
    handle
  })
}

fn stopped(ctx: Context, handles: List(Int)) -> Nil {
  list.each(handles, fn(handle) {
    n.wait_handle(ctx.probe, handle, 15_000) |> should.equal(0)
  })
}

fn wait(ctx: Context, child: n.Child, timeout: Int) -> n.Output {
  n.wait(ctx.probe, child, timeout)
}

fn journal(ctx: Context, identity: String) -> String {
  platform.join(ctx.state, identity <> ".winjob")
}

fn journals(ctx: Context) -> List(String) {
  c.names(ctx.state) |> list.filter(string.ends_with(_, ".winjob"))
}

fn replace_line(
  lines: List(String),
  index: Int,
  value: String,
) -> List(String) {
  lines
  |> list.index_map(fn(line, current) {
    case current == index {
      True -> value
      False -> line
    }
  })
}

fn update_journal(
  ctx: Context,
  identity: String,
  transform: fn(List(String)) -> List(String),
) -> Nil {
  let path = journal(ctx, identity)
  c.write(
    path,
    string.join(
      transform(string.split(string.trim_end(c.read(path)), "\n")),
      "\n",
    )
      <> "\n",
  )
}

fn argument_boundaries(ctx: Context) -> Nil {
  let args = [
    "",
    "two words",
    "embedded\"quote",
    "trailing\\\\",
    "slash\\\"quote",
    "& echo unintended > file",
    "$() ; %PATH%",
    "snowman ☃ 漢字",
  ]
  let #(child, _) = spawn(ctx, ["echo", ..args])
  let result = wait(ctx, child, 15_000)
  c.check_output(result)
  let lines = string.split(string.trim(result.stdout), "\n")
  let assert [_, encoded] = lines
  json.parse(encoded, decode.list(decode.string)) |> should.equal(Ok(args))
  journals(ctx) |> should.equal([])
}

fn exit_after_close(ctx: Context) -> Nil {
  // Observe the VM whose handles the NIF closes, then run that same command
  // under the production helper. Neither fixture may exit before release.
  let ctx = Context(..ctx, fixture: c.env("VP_ACCEPTANCE_ERL"))
  let release = platform.join(ctx.root, "direct-eof.release")
  let fixture =
    n.start(
      ctx.probe,
      ctx.fixture,
      eof_arguments(release),
      ".",
      environment(ctx),
    )
  n.call(
    ctx.probe,
    "process_line",
    [#("id", json.int(fixture.id)), #("timeout", json.int(15_000))],
    20_000,
  )
  |> c.decode(decode.optional(decode.string))
  |> should.equal(None)
  c.eventually("Fixture did not acknowledge closed output", 15_000, fn() {
    c.exists(release <> ".closed")
  })
  n.poll(ctx.probe, fixture) |> should.equal(None)
  c.write(release, "release\n")
  wait(ctx, fixture, 15_000).code |> should.equal(7)
  let release = platform.join(ctx.root, "helper-eof.release")
  let #(child, _) = spawn(ctx, eof_arguments(release))
  c.eventually("Fixture did not close its output", 15_000, fn() {
    c.exists(release <> ".closed")
  })
  n.poll(ctx.probe, child) |> should.equal(None)
  c.write(release, "release\n")
  wait(ctx, child, 15_000).code |> should.equal(7)
}

fn eof_arguments(release: String) -> List(String) {
  ["+S", "1:1", "+SDcpu", "1", "+SDio", "1", "-noshell", "-pa"]
  |> list.append(string.split(c.env("VP_ACCEPTANCE_BEAM_PATHS"), ";"))
  |> list.append([
    "-s", "acceptance@windows@process_fixture", "main", "-s", "erlang", "halt",
    "-extra", "fixture", "exit-after-close", release,
  ])
}

fn control_eof(ctx: Context) -> Nil {
  let #(child, _, handles) = tree(ctx)
  n.close_input(ctx.probe, child)
  wait(ctx, child, 20_000).code |> should.equal(130)
  stopped(ctx, handles)
}

fn verified_stop(ctx: Context) -> Nil {
  let #(child, identity, handles) = tree(ctx)
  let _ = checked_control(ctx, "stop", ["--id", identity])
  let _ = wait(ctx, child, 15_000)
  stopped(ctx, handles)
  c.exists(journal(ctx, identity)) |> should.be_false()
}

fn host_crash(ctx: Context) -> Nil {
  let #(child, _, handles) = tree(ctx)
  n.kill(ctx.probe, child)
  let _ = wait(ctx, child, 15_000)
  stopped(ctx, handles)
  checked_control(ctx, "reap", []).stdout |> string.trim |> should.equal("1")
  journals(ctx) |> should.equal([])
}

fn owner_identity(ctx: Context) -> Nil {
  let #(child, identity, handles) = tree(ctx)
  checked_control(ctx, "reap", []).stdout |> string.trim |> should.equal("0")
  n.poll(ctx.probe, child) |> should.equal(None)
  update_journal(ctx, identity, fn(lines) {
    let assert Ok(value) = list.first(list.drop(lines, 3))
    let assert Ok(number) = int.parse(value)
    replace_line(lines, 3, int.to_string(number + 1))
  })
  checked_control(ctx, "reap", []).stdout |> string.trim |> should.equal("1")
  stopped(ctx, handles)
}

fn host_identity(ctx: Context) -> Nil {
  let #(child, identity, handles) = tree(ctx)
  let unrelated = n.start(ctx.probe, ctx.fixture, [], ".", [])
  update_journal(ctx, identity, fn(lines) {
    lines
    |> replace_line(4, int.to_string(unrelated.pid))
    |> replace_line(5, "1")
  })
  checked_control(ctx, "reap", []).stdout |> string.trim |> should.equal("1")
  n.poll(ctx.probe, unrelated) |> should.equal(None)
  stopped(ctx, handles)
  let _ = wait(ctx, child, 15_000)
  Nil
}

fn owner_death(ctx: Context) -> Nil {
  // The owner is outside the helper's job: its death must be detected by the
  // shipped process host, not by a fixture's own job containment.
  let owner = n.start(ctx.probe, ctx.fixture, [], ".", [])
  let #(child, _) = spawn_for(ctx, owner.pid, ["tree", ctx.root])
  n.line(ctx.probe, child, 20_000) |> should.equal("ready")
  let handles = capture_tree(ctx)
  let host = n.open_process(ctx.probe, child.pid)
  let assert True = host > 0
  n.kill(ctx.probe, owner)
  let _ = wait(ctx, owner, 15_000)
  stopped(ctx, [host, ..handles])
}

fn invalid_journal(ctx: Context) -> Nil {
  let #(child, _, _) = tree(ctx)
  let path = platform.join(ctx.state, "invalid.winjob")
  c.write(path, "invalid\n")
  let assert True = control(ctx, "reap", []).code != 0
  n.poll(ctx.probe, child) |> should.equal(None)
  c.exists(path) |> should.be_true()
}

fn console_mode(ctx: Context) -> Nil {
  let output =
    n.run(
      ctx.probe,
      ctx.helper,
      [
        "run",
        "--owner",
        int.to_string(n.pid(ctx.probe)),
        "--state",
        ctx.state,
        "--no-stdin-monitor",
        "--quiet-ready",
        "--",
        ctx.fixture,
        "echo",
        "console",
      ],
      ".",
      environment(ctx),
      15_000,
    )
  c.check_output(output)
  json.parse(string.trim(output.stdout), decode.list(decode.string))
  |> should.equal(Ok(["console"]))
}

fn frame(payload: BitArray) -> BitArray {
  let size = bit_array.byte_size(payload)
  <<"VPA1":utf8, size:little-size(32), payload:bits>>
}

fn invalid_frames(ctx: Context) -> Nil {
  let invalid = [
    <<"bad frame":utf8>>,
    <<"VPA1":utf8, 1_048_577:little-size(32)>>,
    <<"VPA1":utf8, 12:little-size(32), "short":utf8>>,
    frame(<<1:little-size(32), 1:little-size(32), 255>>),
    frame(<<1:little-size(32), 1:little-size(32), 0>>),
    frame(<<1:little-size(32), 3:little-size(32), "runextra":utf8>>),
  ]
  list.each(invalid, fn(payload) {
    let child = n.start(ctx.probe, ctx.helper, ["--stdin-argv"], ".", [])
    n.write(ctx.probe, child, payload)
    n.close_input(ctx.probe, child)
    let output = wait(ctx, child, 15_000)
    output.code |> should.equal(125)
    string.contains(output.stdout, "VP_PROCESS_V1") |> should.be_false()
  })
}

fn with_adapter_environment(ctx: Context, action: fn() -> Nil) -> Nil {
  let names = ["DATA_DIR", "VP_ACCEPTANCE_FIXTURE_MODULE"]
  let previous = list.map(names, fn(name) { #(name, envoy.get(name)) })
  system.protect(
    fn() {
      envoy.set("DATA_DIR", platform.join(ctx.root, "data"))
      envoy.set(
        "VP_ACCEPTANCE_FIXTURE_MODULE",
        "acceptance@windows@process_fixture",
      )
      action()
    },
    fn() {
      list.each(previous, fn(pair) {
        case pair.1 {
          Ok(value) -> envoy.set(pair.0, value)
          Error(_) -> envoy.unset(pair.0)
        }
      })
    },
  )
}

fn erlang_adapter(ctx: Context) -> Nil {
  with_adapter_environment(ctx, fn() {
    let arguments = [
      "",
      "a\\\"b",
      "ü nicode",
      "漢字 ☃",
      "& no-shell",
      "two \"quoted words\"",
      "trailing\\\\",
      "line\nbreak",
      "tab\tvalue",
      "",
    ]
    let assert Ok(output) =
      shell.run_with_timeout(ctx.fixture, ["echo", ..arguments], 45_000)
    output.exit_code |> should.equal(0)
    json.parse(string.trim(output.stdout), decode.list(decode.string))
    |> should.equal(Ok(arguments))
  })
}

fn erlang_owner_death(ctx: Context) -> Nil {
  with_adapter_environment(ctx, fn() {
    let ready = beam.new_subject()
    let owner =
      beam.spawn_unlinked(fn() {
        let assert Ok(stream) =
          shell.open_stream(ctx.fixture, ["tree", ctx.root])
        let assert shell.OutputLine("ready") = shell.read_stream_line(stream)
        beam.send(ready, Nil)
        beam.sleep_forever()
      })
    system.protect(
      fn() {
        let assert Ok(Nil) = beam.receive(ready, 20_000)
        let handles = capture_tree(ctx)
        beam.kill(owner)
        stopped(ctx, handles)
      },
      fn() { beam.kill(owner) },
    )
  })
}
