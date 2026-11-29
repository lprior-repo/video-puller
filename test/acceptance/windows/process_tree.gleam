import gleam/int
import gleam/list
import gleam/option.{type Option, Some}
import gleam/result

pub type Entry {
  Entry(
    pid: Int,
    parent: Int,
    image: String,
    created: Option(Int),
    error: String,
  )
}

/// A recorded parent PID may outlive its original owner and be reused.
/// Anchor roots to this snapshot, and only follow children born after their
/// current parent. Missing identity information on a candidate is an error.
pub fn descendants(
  entries: List(Entry),
  roots: List(Int),
) -> Result(List(Entry), String) {
  use found <- result.try(
    entries
    |> list.filter(fn(entry) { list.contains(roots, entry.pid) })
    |> list.try_map(fn(entry) {
      use _ <- result.try(creation_time(entry))
      Ok(entry)
    }),
  )
  expand(entries, found)
}

fn expand(
  entries: List(Entry),
  found: List(Entry),
) -> Result(List(Entry), String) {
  let pids = list.map(found, fn(entry) { entry.pid })
  use next <- result.try(
    entries
    |> list.filter(fn(entry) {
      !list.contains(pids, entry.pid) && list.contains(pids, entry.parent)
    })
    |> list.try_fold(found, fn(found, child) {
      let assert Ok(parent) =
        list.find(found, fn(entry) { entry.pid == child.parent })
      use parent_created <- result.try(creation_time(parent))
      use child_created <- result.try(creation_time(child))
      case child_created >= parent_created {
        True -> Ok(list.append(found, [child]))
        False -> Ok(found)
      }
    }),
  )
  case list.length(next) == list.length(found) {
    True -> Ok(next)
    False -> expand(entries, next)
  }
}

fn creation_time(entry: Entry) -> Result(Int, String) {
  case entry.created {
    Some(created) -> Ok(created)
    _ ->
      Error(
        "Cannot verify process creation time: PID "
        <> int.to_string(entry.pid)
        <> " parent "
        <> int.to_string(entry.parent)
        <> " image "
        <> entry.image
        <> " "
        <> entry.error,
      )
  }
}
