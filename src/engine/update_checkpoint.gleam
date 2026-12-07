/// Expiring deployment request shared by the updater and the running scheduler.
import gleam/int
import gleam/result
import gleam/string
import gleam/time/timestamp
import simplifile
import tooling/system

pub fn active(root: String) -> Bool {
  case
    simplifile.read(path(root))
    |> result.replace_error(Nil)
    |> result.try(fn(value) { int.parse(string.trim(value)) })
  {
    Ok(deadline) -> valid_at(deadline, now())
    Error(_) -> False
  }
}

pub fn valid_at(deadline: Int, now: Int) -> Bool {
  deadline > now && deadline - now <= 75 * 60
}

pub fn hold(root: String) -> Result(Nil, String) {
  case simplifile.is_symlink(root) {
    Ok(False) -> system.atomic_write(path(root), int.to_string(now() + 75 * 60))
    _ -> Error("Unsafe update checkpoint directory")
  }
}

pub fn release(root: String) -> Nil {
  let _ = simplifile.delete(path(root))
  Nil
}

fn path(root: String) -> String {
  root <> "/.video-puller-update-checkpoint"
}

fn now() -> Int {
  timestamp.to_unix_seconds_and_nanoseconds(timestamp.system_time()).0
}
