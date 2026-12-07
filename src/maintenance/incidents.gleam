/// Durable incident state. A transient observation must persist before email
/// becomes eligible, and a sent incident stays quiet until recovery.
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/result
import simplifile
import tooling/system

pub type Problem {
  Problem(key: String, message: String, observed_since: Int, delay: Int)
}

pub type Incident {
  Incident(key: String, first_seen: Int, message: String, notified: Bool)
}

pub fn advance(
  previous: List(Incident),
  problems: List(Problem),
  now: Int,
) -> List(Incident) {
  list.map(problems, fn(problem) {
    case list.find(previous, fn(item) { item.key == problem.key }) {
      Ok(item) -> Incident(..item, message: problem.message)
      Error(_) ->
        Incident(
          problem.key,
          int.min(now, problem.observed_since),
          problem.message,
          False,
        )
    }
  })
}

pub fn pending(
  current: List(Incident),
  problems: List(Problem),
  now: Int,
) -> List(Incident) {
  list.filter(current, fn(item) {
    !item.notified
    && case list.find(problems, fn(problem) { problem.key == item.key }) {
      Ok(problem) -> now - item.first_seen >= problem.delay
      Error(_) -> False
    }
  })
}

pub fn id(item: Incident) -> String {
  item.key <> "-" <> int.to_string(item.first_seen)
}

pub fn delivered(items: List(Incident), ids: List(String)) -> List(Incident) {
  list.map(items, fn(item) {
    Incident(..item, notified: item.notified || list.contains(ids, id(item)))
  })
}

pub fn render(item: Incident) -> json.Json {
  json.object([
    #("id", json.string(id(item))),
    #("key", json.string(item.key)),
    #("first_seen", json.int(item.first_seen)),
    #("message", json.string(item.message)),
    #("notified", json.bool(item.notified)),
  ])
}

pub fn read(path: String) -> Result(List(Incident), String) {
  case simplifile.read(path) {
    Error(simplifile.Enoent) -> Ok([])
    Error(_) -> Error("Cannot read maintenance incident state")
    Ok(value) ->
      json.parse(value, decode.list(decoder()))
      |> result.replace_error("Invalid maintenance incident state")
  }
}

pub fn save(path: String, items: List(Incident)) -> Result(Nil, String) {
  system.atomic_write(path, json.to_string(json.array(items, render)))
}

fn decoder() -> decode.Decoder(Incident) {
  use key <- decode.field("key", decode.string)
  use first_seen <- decode.field("first_seen", decode.int)
  use message <- decode.field("message", decode.string)
  use notified <- decode.field("notified", decode.bool)
  decode.success(Incident(key, first_seen, message, notified))
}
