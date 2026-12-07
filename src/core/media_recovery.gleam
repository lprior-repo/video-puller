/// Protect removed media outside the scanned library until its recovery period
/// has elapsed. Every recoverable episode is published before unlinking.
import envoy
import gleam/int
import gleam/list
import gleam/result
import gleam/set
import gleam/string
import infra/platform
import infra/plex
import simplifile
import tooling/system

const receipt = ".video-puller-recovery"

pub fn mark(directory: String, now: Int) -> Result(Nil, String) {
  system.atomic_write(directory <> "/" <> receipt, int.to_string(now))
}

pub fn archive_episode(
  root: String,
  id: String,
  paths: List(String),
  now: Int,
) -> Result(Nil, String) {
  let recovery = root <> "/reconciliation-recovery"
  use _ <- result.try(private_root(recovery))
  let token = system.unique()
  let staging = recovery <> "/." <> token
  let final = recovery <> "/" <> id <> "-" <> token
  use _ <- result.try(private_root(staging))
  system.protect(
    fn() {
      use _ <- result.try(
        list.try_each(paths, fn(path) {
          hardlink(path, staging <> "/" <> platform.basename(path))
        }),
      )
      use _ <- result.try(system.atomic_write(
        staging <> "/original-paths.txt",
        string.join(paths, "\n") <> "\n",
      ))
      use _ <- result.try(mark(staging, now))
      use _ <- result.try(
        simplifile.rename(staging, final)
        |> result.replace_error("Cannot publish episode recovery bundle"),
      )
      simplifile.delete_all(paths)
      |> result.replace_error(
        "Could not remove the archived episode from the managed library",
      )
    },
    fn() {
      let _ = system.remove_tree(staging)
      Nil
    },
  )
}

pub fn archived_paths(root: String) -> Result(set.Set(String), String) {
  let directory = root <> "/reconciliation-recovery"
  case simplifile.read_directory(directory) {
    Error(simplifile.Enoent) -> Ok(set.new())
    Error(_) -> Error("Cannot list watched recovery bundles")
    Ok(names) ->
      names
      |> list.filter(fn(name) { !string.starts_with(name, ".") })
      |> list.try_map(fn(name) { read_originals(directory <> "/" <> name) })
      |> result.map(fn(paths) { set.from_list(list.flatten(paths)) })
  }
}

pub fn purge(root: String, library: String, now: Int) -> Result(Nil, String) {
  case envoy.get("MEDIA_RECOVERY_DAYS") |> result.try(int.parse) {
    Ok(days) if days >= 0 -> {
      use #(kind, scanning, locations, indexed) <- result.try(
        plex.managed_section_inventory_result(),
      )
      case kind == "show" && !scanning && locations == [library] {
        False -> Ok(Nil)
        True -> purge_verified(root, library, now - days * 86_400, indexed)
      }
    }
    _ -> Ok(Nil)
  }
}

pub fn purge_verified(
  root: String,
  library: String,
  cutoff: Int,
  indexed: List(String),
) -> Result(Nil, String) {
  let retired = platform.dirname(library) <> "/retired-library"
  use _ <- result.try(
    purge_root(retired, cutoff, fn(path) {
      let live_prefix = library <> "/" <> platform.basename(path) <> "/"
      Ok(!list.any(indexed, fn(file) { string.starts_with(file, live_prefix) }))
    }),
  )
  let paths = set.from_list(indexed)
  purge_root(root <> "/reconciliation-recovery", cutoff, fn(bundle) {
    use originals <- result.try(read_originals(bundle))
    Ok(!list.any(originals, fn(original) { set.contains(paths, original) }))
  })
}

fn purge_root(
  root: String,
  cutoff: Int,
  clear: fn(String) -> Result(Bool, String),
) -> Result(Nil, String) {
  case simplifile.is_symlink(root) {
    Error(simplifile.Enoent) -> Ok(Nil)
    Ok(False) -> {
      use names <- result.try(
        simplifile.read_directory(root)
        |> result.replace_error("Cannot list media recovery directory"),
      )
      list.try_each(names, fn(name) {
        let path = root <> "/" <> name
        case
          !string.starts_with(name, ".")
          && simplifile.is_symlink(path) == Ok(False)
          && simplifile.is_directory(path) == Ok(True)
        {
          True -> purge_bundle(path, cutoff, clear)
          False -> Ok(Nil)
        }
      })
    }
    _ -> Error("Unsafe media recovery directory")
  }
}

fn purge_bundle(
  path: String,
  cutoff: Int,
  clear: fn(String) -> Result(Bool, String),
) -> Result(Nil, String) {
  let marker = path <> "/" <> receipt
  case simplifile.is_symlink(marker) {
    Ok(False) ->
      case
        simplifile.read(marker)
        |> result.replace_error(Nil)
        |> result.try(int.parse)
      {
        Ok(created) if created > 0 && created <= cutoff -> {
          use cleared <- result.try(clear(path))
          case cleared {
            True -> system.remove_tree(path)
            False -> Ok(Nil)
          }
        }
        _ -> Ok(Nil)
      }
    _ -> Ok(Nil)
  }
}

fn read_originals(directory: String) -> Result(List(String), String) {
  let path = directory <> "/original-paths.txt"
  case simplifile.is_symlink(directory), simplifile.is_symlink(path) {
    Ok(False), Ok(False) ->
      simplifile.read(path)
      |> result.replace_error("Cannot read watched recovery receipt")
      |> result.map(fn(paths) { string.split(string.trim(paths), "\n") })
    _, _ -> Error("Unsafe watched recovery receipt")
  }
}

fn private_root(path: String) -> Result(Nil, String) {
  case simplifile.is_symlink(path) {
    Ok(False) | Error(simplifile.Enoent) -> system.private_directory(path)
    _ -> Error("Unsafe media recovery directory")
  }
}

@external(erlang, "media_recovery_ffi", "hardlink")
fn hardlink(source: String, destination: String) -> Result(Nil, String)
