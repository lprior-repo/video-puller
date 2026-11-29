import acceptance/windows/native
import envoy
import gleam/int
import gleam/io
import gleam/json
import infra/platform
import simplifile
import tooling/system

pub fn main() -> Nil {
  let assert [_, mode, ..arguments] = system.arguments()
  case mode, arguments {
    "echo", values ->
      io.println(json.to_string(json.array(values, json.string)))
    "exit-after-close", [release] -> {
      close_output()
      let assert Ok(_) = simplifile.write(release <> ".closed", "closed\n")
      wait_file(release, system.monotonic_ms() + 30_000)
      system.halt(7)
    }
    "sleep", _ -> system.sleep(60_000)
    mode, [directory] if mode == "tree" || mode == "middle" || mode == "leaf" -> {
      let assert Ok(_) =
        simplifile.write(
          platform.join(directory, mode <> ".pid"),
          int.to_string(system.pid()),
        )
      case mode {
        "leaf" -> Nil
        _ -> {
          let assert Ok(module) = envoy.get("VP_ACCEPTANCE_FIXTURE_MODULE")
          let assert Ok(executable) = envoy.get("VP_ACCEPTANCE_NATIVE_PROBE")
          let _ = envoy.set("VP_ACCEPTANCE_FIXTURE_MODULE", "")
          let probe = native.start_probe()
          let next = case mode {
            "tree" -> "middle"
            _ -> "leaf"
          }
          let _ =
            native.start(probe, executable, [next, directory], directory, [
              #("VP_ACCEPTANCE_FIXTURE_MODULE", module),
            ])
          wait_file(
            platform.join(directory, "leaf.pid"),
            system.monotonic_ms() + 15_000,
          )
        }
      }
      case mode {
        "tree" -> io.println("ready")
        _ -> Nil
      }
      forever()
    }
    _, _ -> panic as "Unknown process fixture invocation"
  }
}

fn wait_file(path: String, deadline: Int) -> Nil {
  case simplifile.is_file(path) {
    Ok(True) -> Nil
    _ -> {
      let assert True = system.monotonic_ms() < deadline
      system.sleep(20)
      wait_file(path, deadline)
    }
  }
}

fn forever() -> Nil {
  system.sleep(1000)
  forever()
}

@external(erlang, "acceptance_stdio_ffi", "close_output")
fn close_output() -> Nil
