/// Typed browser operations. Scenarios and retrying assertions are Gleam code;
/// the Node adapter only forwards calls to the installed Playwright driver.
import acceptance/support/driver.{type Driver}
import acceptance/windows/common
import gleam/bit_array
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/int
import gleam/json.{type Json}
import gleam/option.{type Option, None, Some}
import gleam/string
import tooling/system

pub type Page {
  Page(driver: Driver)
}

pub type Locator {
  Locator(
    kind: String,
    value: String,
    name: String,
    exact: Bool,
    parent: Option(Locator),
  )
}

pub type State {
  State(
    count: Int,
    visible: Bool,
    enabled: Bool,
    checked: Bool,
    text: String,
    value: String,
  )
}

pub type Response {
  Response(status: Int, text: String)
}

pub fn css(value: String) -> Locator {
  Locator("css", value, "", True, None)
}

pub fn role(value: String, name: String) -> Locator {
  Locator("role", value, name, True, None)
}

pub fn label(value: String) -> Locator {
  Locator("label", value, "", True, None)
}

pub fn text(value: String) -> Locator {
  Locator("text", value, "", True, None)
}

pub fn containing_text(value: String) -> Locator {
  Locator("text", value, "", False, None)
}

pub fn within(parent: Locator, child: Locator) -> Locator {
  Locator(..child, parent: Some(parent))
}

fn locator_json(locator: Locator) -> Json {
  let fields = [
    #("kind", json.string(locator.kind)),
    #("value", json.string(locator.value)),
    #("name", json.string(locator.name)),
    #("exact", json.bool(locator.exact)),
  ]
  json.object(case locator.parent {
    None -> fields
    Some(parent) -> [#("parent", locator_json(parent)), ..fields]
  })
}

fn response_decoder() -> decode.Decoder(Result(Dynamic, String)) {
  use ok <- decode.field("ok", decode.bool)
  case ok {
    True -> {
      use value <- decode.field("value", decode.dynamic)
      decode.success(Ok(value))
    }
    False -> {
      use message <- decode.field("error", decode.string)
      decode.success(Error(message))
    }
  }
}

fn call(page: Page, op: String, fields: List(#(String, Json))) -> Dynamic {
  let assert Ok(response) =
    driver.call(
      page.driver,
      json.object([#("op", json.string(op)), ..fields]),
      45_000,
    )
  let assert Ok(result) = decode.run(response, response_decoder())
  case result {
    Ok(value) -> value
    Error(message) -> panic as message
  }
}

pub fn open(url: String, bridge_path: String) -> Page {
  let assert Ok(connection) = driver.start("node", [bridge_path], ".")
  let page = Page(connection)
  case
    system.attempt(fn() {
      let _ =
        call(page, "launch", [
          #("channel", json.string("msedge")),
          #("allowed_origin", json.string(url)),
          #(
            "viewport",
            json.object([
              #("width", json.int(1440)),
              #("height", json.int(1080)),
            ]),
          ),
          #(
            "permissions",
            json.array(["clipboard-read", "clipboard-write"], json.string),
          ),
        ])
      Nil
    })
  {
    Ok(_) -> page
    Error(message) -> {
      driver.stop(connection)
      panic as message
    }
  }
}

pub fn close(page: Page) -> Nil {
  let _ =
    system.attempt(fn() {
      let _ = call(page, "close", [])
      Nil
    })
  driver.stop(page.driver)
}

pub fn goto(page: Page, url: String) -> Int {
  let assert Ok(status) =
    call(page, "goto", [
      #("url", json.string(url)),
      #("wait_until", json.string("networkidle")),
    ])
    |> decode.run(decode.int)
  status
}

pub fn reload(page: Page) -> Nil {
  let _ = call(page, "reload", [#("wait_until", json.string("networkidle"))])
  Nil
}

pub fn title(page: Page) -> String {
  let assert Ok(value) = call(page, "title", []) |> decode.run(decode.string)
  value
}

pub fn url(page: Page) -> String {
  let assert Ok(value) = call(page, "url", []) |> decode.run(decode.string)
  value
}

pub fn evaluate(
  page: Page,
  expression: String,
  decoder: decode.Decoder(a),
) -> a {
  let assert Ok(value) =
    call(page, "evaluate", [#("expression", json.string(expression))])
    |> decode.run(decoder)
  value
}

pub fn screenshot(page: Page, path: String) -> Nil {
  let _ = call(page, "screenshot", [#("path", json.string(path))])
  Nil
}

pub fn viewport(page: Page, width: Int, height: Int) -> Nil {
  let _ =
    call(page, "viewport", [
      #(
        "size",
        json.object([#("width", json.int(width)), #("height", json.int(height))]),
      ),
    ])
  Nil
}

pub fn errors(page: Page) -> List(String) {
  let assert Ok(value) =
    call(page, "errors", []) |> decode.run(decode.list(decode.string))
  value
}

pub fn request(
  page: Page,
  method: String,
  url: String,
  form: List(#(String, String)),
  headers: List(#(String, String)),
) -> Response {
  let decoder = {
    use status <- decode.field("status", decode.int)
    use text <- decode.field("text", decode.string)
    decode.success(Response(status, text))
  }
  let assert Ok(value) =
    call(page, "request", [
      #("method", json.string(method)),
      #("url", json.string(url)),
      #("form", json.object(list_pairs(form))),
      #("headers", json.object(list_pairs(headers))),
    ])
    |> decode.run(decoder)
  value
}

fn list_pairs(pairs: List(#(String, String))) -> List(#(String, Json)) {
  case pairs {
    [] -> []
    [#(key, value), ..rest] -> [#(key, json.string(value)), ..list_pairs(rest)]
  }
}

pub fn get(page: Page, url: String) -> Response {
  request(page, "GET", url, [], [])
}

fn state_decoder() -> decode.Decoder(State) {
  use count <- decode.field("count", decode.int)
  use visible <- decode.field("visible", decode.bool)
  use enabled <- decode.field("enabled", decode.bool)
  use checked <- decode.field("checked", decode.bool)
  use text <- decode.field("text", decode.string)
  use value <- decode.field("value", decode.string)
  decode.success(State(count, visible, enabled, checked, text, value))
}

pub fn state(page: Page, locator: Locator) -> State {
  let assert Ok(value) =
    call(page, "state", [#("locator", locator_json(locator))])
    |> decode.run(state_decoder())
  value
}

pub fn attribute(page: Page, locator: Locator, name: String) -> String {
  let assert Ok(value) =
    call(page, "attribute", [
      #("locator", locator_json(locator)),
      #("name", json.string(name)),
    ])
    |> decode.run(decode.string)
  value
}

fn action(
  page: Page,
  op: String,
  locator: Locator,
  fields: List(#(String, Json)),
) -> Nil {
  let _ = call(page, op, [#("locator", locator_json(locator)), ..fields])
  Nil
}

pub fn fill(page: Page, locator: Locator, value: String) -> Nil {
  action(page, "fill", locator, [#("value", json.string(value))])
}

pub fn click(page: Page, locator: Locator) -> Nil {
  action(page, "click", locator, [])
}

pub fn check(page: Page, locator: Locator, value: Bool) -> Nil {
  action(page, "check", locator, [#("value", json.bool(value))])
}

pub fn select(page: Page, locator: Locator, value: String) -> Nil {
  action(page, "select", locator, [#("value", json.string(value))])
}

pub fn press(page: Page, value: String) -> Nil {
  let _ = call(page, "press", [#("value", json.string(value))])
  Nil
}

pub fn type_text(page: Page, value: String) -> Nil {
  let _ = call(page, "type", [#("value", json.string(value))])
  Nil
}

pub fn navigate(page: Page, locator: Locator) -> Int {
  let assert Ok(value) =
    call(page, "navigate", [#("locator", locator_json(locator))])
    |> decode.run(decode.int)
  value
}

pub fn upload(page: Page, locator: Locator, bytes: BitArray) -> Nil {
  action(page, "upload", locator, [
    #("name", json.string("subscriptions.txt")),
    #("mime_type", json.string("text/plain")),
    #("base64", json.string(bit_array.base64_encode(bytes, True))),
  ])
}

pub fn download(page: Page, locator: Locator) -> #(String, String) {
  let decoder = {
    use name <- decode.field("name", decode.string)
    use bytes <- decode.field("base64", decode.string)
    decode.success(#(name, bytes))
  }
  let assert Ok(#(name, bytes)) =
    call(page, "download", [#("locator", locator_json(locator))])
    |> decode.run(decoder)
  let assert Ok(raw) = bit_array.base64_decode(bytes)
  let assert Ok(text) = bit_array.to_string(raw)
  #(name, text)
}

pub fn assert_that(value: Bool, message: String) -> Nil {
  case value {
    True -> Nil
    False -> panic as message
  }
}

pub fn equal(actual: a, expected: a, message: String) -> Nil {
  assert_that(actual == expected, message)
}

pub fn eventually(
  timeout_ms: Int,
  description: String,
  predicate: fn() -> Bool,
) -> Nil {
  common.eventually(description, timeout_ms, predicate)
}

pub fn expect(
  page: Page,
  locator: Locator,
  timeout_ms: Int,
  description: String,
  predicate: fn(State) -> Bool,
) -> Nil {
  eventually(
    timeout_ms,
    description <> " (" <> json.to_string(locator_json(locator)) <> ")",
    fn() { predicate(state(page, locator)) },
  )
}

pub fn visible(page: Page, locator: Locator) -> Nil {
  expect(page, locator, 15_000, "visible", fn(state) {
    state.count == 1 && state.visible
  })
}

pub fn value(page: Page, locator: Locator, expected: String) -> Nil {
  expect(page, locator, 15_000, "input value " <> expected, fn(state) {
    state.count == 1 && state.value == expected
  })
}

pub fn contains(
  page: Page,
  locator: Locator,
  expected: String,
  timeout: Int,
) -> Nil {
  expect(page, locator, timeout, "text containing " <> expected, fn(state) {
    state.count == 1 && string.contains(state.text, expected)
  })
}

pub fn text_is(page: Page, locator: Locator, expected: String) -> Nil {
  expect(page, locator, 15_000, "text " <> expected, fn(state) {
    state.count == 1 && string.trim(state.text) == expected
  })
}

pub fn count(page: Page, locator: Locator, expected: Int) -> Nil {
  expect(page, locator, 15_000, "count " <> int.to_string(expected), fn(state) {
    state.count == expected
  })
}

pub fn checked(page: Page, locator: Locator, expected: Bool) -> Nil {
  expect(page, locator, 15_000, "checked state", fn(state) {
    state.count == 1 && state.checked == expected
  })
}

pub fn enabled(
  page: Page,
  locator: Locator,
  expected: Bool,
  timeout: Int,
) -> Nil {
  expect(page, locator, timeout, "enabled state", fn(state) {
    state.count == 1 && state.enabled == expected
  })
}

pub fn url_is(page: Page, expected: String) -> Nil {
  eventually(15_000, "URL " <> expected, fn() { url(page) == expected })
}
