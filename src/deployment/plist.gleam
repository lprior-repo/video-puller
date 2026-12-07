import gleam/float
import gleam/int
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import tooling/system.{type Xml, Element, Text}

pub fn decode(contents: String) -> Result(json.Json, String) {
  use root <- result.try(system.parse_xml(contents))
  case root {
    Element("plist", _, children) ->
      case elements(children) {
        [value] -> value_json(value)
        _ -> Error("Invalid property list root")
      }
    _ -> Error("Expected a property list")
  }
}

pub fn elements(children: List(Xml)) -> List(Xml) {
  list.filter(children, fn(node) {
    case node {
      Element(_, _, _) -> True
      Text(_) -> False
    }
  })
}

pub fn text(node: Xml) -> String {
  case node {
    Text(value) -> value
    Element(_, _, children) -> children |> list.map(text) |> string.concat
  }
}

fn value_json(node: Xml) -> Result(json.Json, String) {
  case node {
    Element("dict", _, children) ->
      dictionary(elements(children), []) |> result.map(json.object)
    Element("array", _, children) ->
      list.try_map(elements(children), value_json)
      |> result.map(fn(values) { json.array(values, fn(v) { v }) })
    Element("string", _, _) | Element("date", _, _) | Element("data", _, _) ->
      Ok(json.string(text(node)))
    Element("integer", _, _) ->
      int.parse(string.trim(text(node)))
      |> result.map(json.int)
      |> result.replace_error("Invalid property list integer")
    Element("real", _, _) -> {
      let value = string.trim(text(node))
      case float.parse(value) {
        Ok(number) -> Ok(json.float(number))
        Error(_) ->
          int.parse(value)
          |> result.map(fn(number) { json.float(int.to_float(number)) })
          |> result.replace_error("Invalid property list real")
      }
    }
    Element("true", _, _) -> Ok(json.bool(True))
    Element("false", _, _) -> Ok(json.bool(False))
    _ -> Error("Unsupported property list value")
  }
}

fn dictionary(
  nodes: List(Xml),
  accumulated: List(#(String, json.Json)),
) -> Result(List(#(String, json.Json)), String) {
  case nodes {
    [] -> Ok(list.reverse(accumulated))
    [Element("key", _, _) as key, value, ..rest] -> {
      use value <- result.try(value_json(value))
      dictionary(rest, [#(text(key), value), ..accumulated])
    }
    _ -> Error("Invalid property list dictionary")
  }
}

pub fn escape(value: String) -> String {
  value
  |> string.replace("&", "&amp;")
  |> string.replace("<", "&lt;")
  |> string.replace(">", "&gt;")
  |> string.replace("\"", "&quot;")
  |> string.replace("'", "&apos;")
}

pub fn document(dictionary: List(#(String, String))) -> String {
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<plist version=\"1.0\"><dict>"
  <> {
    dictionary
    |> list.map(fn(entry) { "<key>" <> escape(entry.0) <> "</key>" <> entry.1 })
    |> string.concat
  }
  <> "</dict></plist>\n"
}

pub fn string_value(value: String) -> String {
  "<string>" <> escape(value) <> "</string>"
}

pub fn strings(values: List(String)) -> String {
  "<array>"
  <> { values |> list.map(string_value) |> string.concat }
  <> "</array>"
}

pub fn string_dictionary(values: List(#(String, String))) -> String {
  "<dict>"
  <> {
    values
    |> list.map(fn(entry) {
      "<key>" <> escape(entry.0) <> "</key>" <> string_value(entry.1)
    })
    |> string.concat
  }
  <> "</dict>"
}
