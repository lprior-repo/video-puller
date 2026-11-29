import acceptance/windows/native
import envoy
import gleam/bit_array
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import infra/db
import infra/platform
import simplifile
import sqlight
import tooling/system

pub fn env(name: String) -> String {
  let assert Ok(value) = envoy.get(name)
  value
}

pub fn exists(path: String) -> Bool {
  simplifile.is_file(path) |> result.unwrap(False)
}

pub fn directory(path: String) -> Nil {
  let assert Ok(_) = simplifile.create_directory_all(path)
  Nil
}

pub fn read(path: String) -> String {
  let assert Ok(value) = simplifile.read(path)
  value
}

pub fn write(path: String, value: String) -> Nil {
  let assert Ok(_) = simplifile.write(path, value)
  Nil
}

pub fn delete(path: String) -> Nil {
  let _ = simplifile.delete(path)
  Nil
}

pub fn names(path: String) -> List(String) {
  simplifile.read_directory(path) |> result.unwrap([])
}

pub fn files(path: String) -> List(String) {
  names(path)
  |> list.flat_map(fn(name) {
    let child = platform.join(path, name)
    case simplifile.is_directory(child) |> result.unwrap(False) {
      True -> files(child)
      False -> [child]
    }
  })
}

pub fn eventually(
  description: String,
  timeout: Int,
  predicate: fn() -> Bool,
) -> Nil {
  until(description, system.monotonic_ms() + timeout, predicate)
}

fn until(description: String, deadline: Int, predicate: fn() -> Bool) -> Nil {
  case predicate() {
    True -> Nil
    False -> {
      let assert True = system.monotonic_ms() < deadline as description
      system.sleep(100)
      until(description, deadline, predicate)
    }
  }
}

pub fn decode(value: Dynamic, decoder: decode.Decoder(a)) -> a {
  let assert Ok(value) = decode.run(value, decoder)
  value
}

pub fn string_field(value: Dynamic, field: String) -> String {
  decode(value, decode.at([field], decode.string))
}

pub fn int_field(value: Dynamic, field: String) -> Int {
  decode(value, decode.at([field], decode.int))
}

pub fn bool_field(value: Dynamic, field: String) -> Bool {
  decode(value, decode.at([field], decode.bool))
}

pub fn json_file(path: String) -> Dynamic {
  let assert Ok(value) = json.parse(read(path), decode.dynamic)
  value
}

pub fn get_json(url: String) -> Result(Dynamic, Nil) {
  use response <- result.try(
    system.request(url, [], 2000) |> result.replace_error(Nil),
  )
  case response.status {
    200 ->
      json.parse_bits(response.body, decode.dynamic)
      |> result.replace_error(Nil)
    _ -> Error(Nil)
  }
}

pub fn health(url: String) -> Bool {
  case get_json(url <> "/health") {
    Ok(value) ->
      case decode.run(value, decode.at(["status"], decode.string)) {
        Ok("ok") -> True
        _ -> False
      }
    _ -> False
  }
}

pub fn get_text(url: String) -> String {
  let assert Ok(response) = system.request(url, [], 5000)
  let assert 200 = response.status
  let assert Ok(text) = bit_array.to_string(response.body)
  text
}

pub fn settings(url: String, values: List(#(String, String))) -> Nil {
  let body =
    list.map(values, fn(pair) { pair.0 <> "=" <> pair.1 })
    |> string.join("&")
    |> bit_array.from_string
  let assert Ok(response) =
    system.request_with(
      "POST",
      url <> "/subscriptions/settings",
      [#("Origin", url), #("Content-Type", "application/x-www-form-urlencoded")],
      body,
      15_000,
    )
  let assert True = list.contains([200, 302, 303], response.status)
  Nil
}

pub fn ps(
  probe: native.Probe,
  script: String,
  arguments: List(String),
  timeout: Int,
) -> native.Output {
  let shell =
    platform.join(
      env("WINDIR"),
      "System32/WindowsPowerShell/v1.0/powershell.exe",
    )
  native.run(
    probe,
    shell,
    [
      "-NoLogo",
      "-NoProfile",
      "-NonInteractive",
      "-ExecutionPolicy",
      "Bypass",
      "-File",
      script,
      ..arguments
    ],
    ".",
    [],
    timeout,
  )
}

pub fn check_output(output: native.Output) -> Nil {
  let assert 0 = output.code as { output.stdout <> output.stderr }
  Nil
}

pub fn query(path: String, sql: String, decoder: decode.Decoder(a)) -> List(a) {
  let assert Ok(connection) = db.connect(path)
  system.protect(
    fn() {
      let assert Ok(_) = sqlight.exec("PRAGMA busy_timeout=5000", connection)
      let assert Ok(rows) = sqlight.query(sql, connection, [], decoder)
      rows
    },
    fn() {
      let _ = db.close(connection)
      Nil
    },
  )
}

pub fn query_int(path: String, sql: String) -> Int {
  let assert [value] = query(path, sql, decode.at([0], decode.int))
  value
}

pub fn check_database(path: String) -> Nil {
  let assert ["ok"] =
    query(path, "PRAGMA quick_check", decode.at([0], decode.string))
  Nil
}

pub fn basename(path: String) -> String {
  platform.basename(path)
}

pub fn capture_owned(
  probe: native.Probe,
  pid: Int,
  capture_dir: String,
  label: String,
) -> Nil {
  directory(capture_dir)
  let observed = native.windows(probe, native.descendants(probe, [pid]))
  let details =
    list.index_map(observed, fn(window, index) {
      case index < 4 {
        True -> {
          let _ =
            system.attempt(fn() {
              native.capture(
                probe,
                window,
                platform.join(
                  capture_dir,
                  label <> "-" <> string.inspect(index) <> ".png",
                ),
              )
            })
          Nil
        }
        False -> Nil
      }
      json.object([
        #("window", window_json(window)),
        #("controls", json.array(native.children(probe, window), window_json)),
      ])
    })
  write(
    platform.join(capture_dir, label <> ".json"),
    json.to_string(json.array(details, fn(value) { value })),
  )
}

fn window_json(window: native.Window) -> json.Json {
  json.object([
    #("handle", json.int(window.handle)),
    #("pid", json.int(window.pid)),
    #("title", json.string(window.title)),
    #("class_name", json.string(window.class_name)),
    #("visible", json.bool(window.visible)),
    #("enabled", json.bool(window.enabled)),
    #("control_id", json.int(window.control_id)),
    #("owner_handle", json.int(window.owner_handle)),
    #("parent_handle", json.int(window.parent_handle)),
  ])
}
