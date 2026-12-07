/// Operating-system primitives shared by Gleam release tools and acceptance tests.
import gleam/bit_array
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import infra/platform
import simplifile

pub type CommandResult {
  CommandResult(exit_code: Int, output: String)
}

pub type HttpResponse {
  HttpResponse(status: Int, body: BitArray, headers: List(#(String, String)))
}

pub type Xml {
  Element(
    name: String,
    attributes: List(#(String, String)),
    children: List(Xml),
  )
  Text(String)
}

pub type Lock

pub fn run(
  executable: String,
  arguments: List(String),
  directory: String,
  input: String,
  timeout_ms: Int,
) -> Result(CommandResult, String) {
  run_with_env(executable, arguments, directory, [], input, timeout_ms)
}

@external(erlang, "tooling_system_ffi", "run")
pub fn run_with_env(
  executable: String,
  arguments: List(String),
  directory: String,
  environment: List(#(String, String)),
  input: String,
  timeout_ms: Int,
) -> Result(CommandResult, String)

pub fn checked(
  executable: String,
  arguments: List(String),
  directory: String,
  timeout_ms: Int,
) -> Result(String, String) {
  use response <- result.try(run(
    executable,
    arguments,
    directory,
    "",
    timeout_ms,
  ))
  case response.exit_code {
    0 -> Ok(string.trim(response.output))
    _ -> Error("Command failed: " <> platform.basename(executable))
  }
}

@external(erlang, "tooling_system_ffi", "temp_directory")
pub fn temp_directory(prefix: String) -> Result(String, String)

@external(erlang, "tooling_system_ffi", "free_port")
pub fn free_port() -> Int

@external(erlang, "tooling_system_ffi", "sha256")
pub fn sha256(path: String) -> Result(String, String)

@external(erlang, "tooling_system_ffi", "request")
pub fn request(
  url: String,
  headers: List(#(String, String)),
  timeout_ms: Int,
) -> Result(HttpResponse, String)

@external(erlang, "tooling_system_ffi", "request_with")
pub fn request_with(
  method: String,
  url: String,
  headers: List(#(String, String)),
  body: BitArray,
  timeout_ms: Int,
) -> Result(HttpResponse, String)

@external(erlang, "tooling_system_ffi", "parse_xml")
pub fn parse_xml(contents: String) -> Result(Xml, String)

@external(erlang, "tooling_system_ffi", "monotonic_ms")
pub fn monotonic_ms() -> Int

@external(erlang, "tooling_system_ffi", "utc_timestamp")
pub fn utc_timestamp() -> String

@external(erlang, "tooling_system_ffi", "sleep")
pub fn sleep(milliseconds: Int) -> Nil

@external(erlang, "tooling_system_ffi", "protect")
pub fn protect(action: fn() -> a, cleanup: fn() -> Nil) -> a

@external(erlang, "tooling_system_ffi", "attempt")
pub fn attempt(action: fn() -> Nil) -> Result(Nil, String)

@external(erlang, "tooling_system_ffi", "pid")
pub fn pid() -> Int

@external(erlang, "tooling_system_ffi", "environment")
pub fn environment() -> List(#(String, String))

@external(erlang, "tooling_system_ffi", "arguments")
pub fn arguments() -> List(String)

@external(erlang, "tooling_system_ffi", "change_mode")
pub fn change_mode(path: String, mode: Int) -> Result(Nil, String)

@external(erlang, "tooling_system_ffi", "file_mode")
pub fn file_mode(path: String) -> Result(Int, String)

@external(erlang, "tooling_system_ffi", "owner_uid")
pub fn owner_uid(path: String) -> Result(Int, String)

@external(erlang, "tooling_system_ffi", "current_uid")
pub fn current_uid() -> Int

@external(erlang, "tooling_system_ffi", "acquire_lock")
pub fn acquire_lock(path: String) -> Result(Lock, String)

@external(erlang, "tooling_system_ffi", "release_lock")
pub fn release_lock(lock: Lock) -> Nil

@external(erlang, "tooling_system_ffi", "exclusive_write")
fn exclusive_write(path: String, bytes: BitArray) -> Result(Nil, String)

@external(erlang, "tooling_system_ffi", "read_link")
fn read_link(path: String) -> Result(Option(String), String)

@external(erlang, "tooling_system_ffi", "unique")
pub fn unique() -> String

@external(erlang, "erlang", "halt")
pub fn halt(code: Int) -> Nil

pub fn private_directory(path: String) -> Result(Nil, String) {
  case simplifile.is_directory(path) |> result.unwrap(False) {
    True -> Ok(Nil)
    False -> {
      use _ <- result.try(
        simplifile.create_directory_all(path)
        |> result.replace_error("Cannot create private directory"),
      )
      change_mode(path, 448)
    }
  }
}

pub fn atomic_write(path: String, contents: String) -> Result(Nil, String) {
  atomic_write_bits(path, bit_array.from_string(contents))
}

pub fn atomic_write_bits(
  path: String,
  contents: BitArray,
) -> Result(Nil, String) {
  let temporary = path <> ".tmp-" <> unique()
  protect(
    fn() {
      use _ <- result.try(exclusive_write(temporary, contents))
      simplifile.rename(temporary, path)
      |> result.replace_error("Cannot publish private file")
    },
    fn() {
      let _ = simplifile.delete(temporary)
      Nil
    },
  )
}

pub fn remove_tree(path: String) -> Result(Nil, String) {
  case simplifile.is_directory(path) |> result.unwrap(False) {
    True ->
      simplifile.delete(path)
      |> result.replace_error("Cannot remove directory")
    False -> {
      case simplifile.is_file(path) |> result.unwrap(False) {
        True ->
          simplifile.delete(path) |> result.replace_error("Cannot remove file")
        False -> Ok(Nil)
      }
    }
  }
}

pub fn copy_tree(source: String, destination: String) -> Result(Nil, String) {
  case simplifile.is_directory(source) |> result.unwrap(False) {
    True -> {
      use _ <- result.try(
        simplifile.create_directory_all(destination)
        |> result.replace_error("Cannot create copy directory"),
      )
      use names <- result.try(
        simplifile.read_directory(source)
        |> result.replace_error("Cannot list copy source"),
      )
      list.try_each(names, fn(name) {
        copy_tree(platform.join(source, name), platform.join(destination, name))
      })
    }
    False -> {
      use _ <- result.try(
        simplifile.copy_file(source, destination)
        |> result.replace_error("Cannot copy file"),
      )
      use mode <- result.try(file_mode(source))
      change_mode(destination, mode)
    }
  }
}

pub fn canonical_path(path: String) -> Result(String, String) {
  let absolute = platform.absolute_path(path)
  let parts = string.split(absolute, "/")
  case parts {
    ["", ..rest] -> resolve_parts("/", rest, 40)
    [drive, ..rest] -> resolve_parts(drive <> "/", rest, 40)
    [] -> Error("Cannot resolve path")
  }
}

fn resolve_parts(
  root: String,
  parts: List(String),
  links: Int,
) -> Result(String, String) {
  case parts {
    [] -> Ok(root)
    ["", ..rest] | [".", ..rest] -> resolve_parts(root, rest, links)
    ["..", ..rest] -> resolve_parts(platform.dirname(root), rest, links)
    [part, ..rest] -> {
      let next = platform.join(root, part)
      use target <- result.try(read_link(next))
      case target {
        None -> resolve_parts(next, rest, links)
        Some(_) if links <= 0 -> Error("Too many symbolic links")
        Some(target) -> {
          let target = platform.join(root, target)
          let components = string.split(platform.absolute_path(target), "/")
          case components {
            ["", ..components] ->
              resolve_parts("/", list.append(components, rest), links - 1)
            [drive, ..components] ->
              resolve_parts(
                drive <> "/",
                list.append(components, rest),
                links - 1,
              )
            [] -> Error("Cannot resolve symbolic link")
          }
        }
      }
    }
  }
}
