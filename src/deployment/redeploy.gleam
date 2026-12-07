/// Transactional replacement of an explicitly configured local installation.
import deployment/checks.{type Health, type Installation}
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

pub type Effects {
  Effects(
    run: fn(List(String), Int) -> Result(String, String),
    health: fn(Installation) -> Result(Health, String),
    plex: fn(Installation) -> Result(json.Json, String),
    now: fn() -> Int,
    pause: fn(Int) -> Nil,
  )
}

pub fn effects() -> Effects {
  Effects(
    run: fn(args, timeout) {
      case args {
        [program, ..rest] -> system.checked(program, rest, "", timeout)
        [] -> Error("Missing command")
      }
    },
    health: fn(installation) { checks.wait_health(installation, 45_000) },
    plex: checks.verify_plex,
    now: system.monotonic_ms,
    pause: system.sleep,
  )
}

pub fn stop_service(
  installation: Installation,
  effect: Effects,
) -> Result(Nil, String) {
  use _ <- result.try(effect.run(
    ["launchctl", "bootout", installation.target],
    45_000,
  ))
  wait_unloaded(installation, effect, effect.now() + 45_000)
}

fn wait_unloaded(
  installation: Installation,
  effect: Effects,
  deadline: Int,
) -> Result(Nil, String) {
  case effect.now() >= deadline {
    True -> Error("LaunchAgent did not finish unloading; release unchanged")
    False ->
      case effect.run(["launchctl", "print", installation.target], 5000) {
        Error(_) -> Ok(Nil)
        Ok(_) -> {
          effect.pause(500)
          wait_unloaded(installation, effect, deadline)
        }
      }
  }
}

pub fn start_service(
  installation: Installation,
  effect: Effects,
) -> Result(Nil, String) {
  start_until(installation, effect, effect.now() + 45_000)
}

fn start_until(
  installation: Installation,
  effect: Effects,
  deadline: Int,
) -> Result(Nil, String) {
  case effect.now() >= deadline {
    True -> Error("LaunchAgent could not restart after bounded retries")
    False -> {
      let domain =
        installation.target
        |> string.split("/")
        |> list.take(2)
        |> string.join("/")
      case
        effect.run(
          ["launchctl", "bootstrap", domain, installation.agent],
          10_000,
        )
      {
        Ok(_) -> Ok(Nil)
        Error(_) ->
          case effect.run(["launchctl", "print", installation.target], 5000) {
            Ok(_) -> Ok(Nil)
            Error(_) -> {
              effect.pause(500)
              start_until(installation, effect, deadline)
            }
          }
      }
    }
  }
}

pub fn entries(app: String) -> List(#(String, String)) {
  [
    #("shipment", app <> "/build/erlang-shipment"),
    #("priv", app <> "/priv"),
    #("README.md", app <> "/README.md"),
    #("gleam.toml", app <> "/gleam.toml"),
    #("RELEASE.json", app <> "/RELEASE.json"),
  ]
}

pub fn write_json(path: String, value: json.Json) -> Result(Nil, String) {
  system.atomic_write(path, json.to_string(value) <> "\n")
}

pub fn stage_release(
  source: String,
  stage: String,
  revision: String,
) -> Result(Nil, String) {
  use _ <- result.try(system.private_directory(stage))
  use _ <- result.try(system.copy_tree(
    source <> "/build/erlang-shipment",
    stage <> "/shipment",
  ))
  use _ <- result.try(system.copy_tree(source <> "/priv", stage <> "/priv"))
  use _ <- result.try(
    list.try_each(["README.md", "gleam.toml"], fn(name) {
      system.copy_tree(source <> "/" <> name, stage <> "/" <> name)
    }),
  )
  use hashes <- result.try(tree_hashes(stage <> "/shipment", ""))
  write_json(
    stage <> "/RELEASE.json",
    json.object([
      #("commit", json.string(revision)),
      #("branch", json.string("main")),
      #("deployed_at", json.string(system.utc_timestamp())),
      #("checkpoint_drain", json.bool(True)),
      #(
        "shipment_sha256",
        json.object(
          list.map(hashes, fn(item) { #(item.0, json.string(item.1)) }),
        ),
      ),
    ]),
  )
}

fn tree_hashes(
  root: String,
  relative: String,
) -> Result(List(#(String, String)), String) {
  let path = platform.join(root, relative)
  case simplifile.is_directory(path) |> result.unwrap(False) {
    False -> system.sha256(path) |> result.map(fn(hash) { [#(relative, hash)] })
    True -> {
      use names <- result.try(
        simplifile.read_directory(path)
        |> result.replace_error("Cannot enumerate staged shipment"),
      )
      use groups <- result.try(
        list.try_map(names, fn(name) {
          tree_hashes(root, platform.join(relative, name))
        }),
      )
      Ok(list.flatten(groups))
    }
  }
}

pub fn snapshot_database(
  path: String,
  destination: String,
) -> Result(Nil, String) {
  case simplifile.is_file(path) |> result.unwrap(False) {
    False -> Ok(Nil)
    True -> {
      let uri =
        "file:"
        <> {
          path
          |> string.replace("%", "%25")
          |> string.replace("?", "%3F")
          |> string.replace("#", "%23")
        }
        <> "?mode=rw"
      use database <- result.try(
        db.connect(uri)
        |> result.replace_error("Cannot open existing database for backup"),
      )
      system.protect(
        fn() {
          let temporary = destination <> ".tmp"
          use _ <- result.try(
            db.exec_raw(
              database,
              "VACUUM INTO '" <> string.replace(temporary, "'", "''") <> "'",
            )
            |> result.replace_error("Pre-deployment database backup failed"),
          )
          use backup <- result.try(
            db.connect(temporary)
            |> result.replace_error("Cannot validate database backup"),
          )
          let checked =
            system.protect(
              fn() {
                sqlight.query(
                  "pragma quick_check",
                  on: backup,
                  with: [],
                  expecting: decode.at([0], decode.string),
                )
                |> result.replace_error("Database backup validation failed")
              },
              fn() {
                let _ = db.close(backup)
                Nil
              },
            )
          use rows <- result.try(checked)
          case rows {
            ["ok"] -> {
              use _ <- result.try(system.change_mode(temporary, 384))
              simplifile.rename(temporary, destination)
              |> result.replace_error("Cannot publish database backup")
            }
            _ -> Error("Pre-deployment database backup failed validation")
          }
        },
        fn() {
          let _ = db.close(database)
          Nil
        },
      )
    }
  }
}

pub fn activate(
  installation: Installation,
  stage: String,
  revision: String,
  effect: Effects,
) -> Result(json.Json, String) {
  let backup = platform.dirname(stage) <> "/rollback"
  use _ <- result.try(system.private_directory(backup))
  use agent_bytes <- result.try(
    simplifile.read_bits(installation.agent)
    |> result.replace_error("Cannot read LaunchAgent"),
  )
  use _ <- result.try(system.atomic_write_bits(
    backup <> "/agent.plist",
    agent_bytes,
  ))
  use _ <- result.try(stop_service(installation, effect))
  let database = checks.env(installation, "DB_PATH", "")
  let copied = snapshot_database(database, backup <> "/database.sqlite3")
  case copied {
    Error(message) -> {
      use _ <- result.try(start_service(installation, effect))
      Error(message)
    }
    Ok(_) -> {
      let outcome = swap(entries(installation.app), stage, backup, [], [])
      case outcome {
        Error(#(message, moved, installed)) ->
          rollback(
            installation,
            stage,
            backup,
            agent_bytes,
            moved,
            installed,
            effect,
            message,
          )
        Ok(#(moved, installed)) -> {
          let verification = {
            use _ <- result.try(start_service(installation, effect))
            use health <- result.try(effect.health(installation))
            use plex <- result.try(effect.plex(installation))
            case simplifile.read_bits(installation.agent) {
              Ok(current) if current == agent_bytes -> Ok(#(health, plex))
              _ -> Error("LaunchAgent configuration changed during deployment")
            }
          }
          case verification {
            Error(message) ->
              rollback(
                installation,
                stage,
                backup,
                agent_bytes,
                moved,
                installed,
                effect,
                message,
              )
            Ok(#(_, plex)) ->
              Ok(
                json.object([
                  #("deployed", json.bool(True)),
                  #("commit", json.string(revision)),
                  #("plex", plex),
                  #("configuration_preserved", json.bool(True)),
                  #("rollback_directory", json.string(backup)),
                ]),
              )
          }
        }
      }
    }
  }
}

type Swapped =
  List(#(String, String))

fn swap(
  remaining: Swapped,
  stage: String,
  backup: String,
  moved: Swapped,
  installed: Swapped,
) -> Result(#(Swapped, Swapped), #(String, Swapped, Swapped)) {
  case remaining {
    [] -> Ok(#(moved, installed))
    [#(name, destination), ..rest] -> {
      let prepared = {
        use _ <- result.try(
          simplifile.create_directory_all(platform.dirname(destination))
          |> result.replace_error("Cannot create release directory"),
        )
        let exists =
          { simplifile.is_directory(destination) |> result.unwrap(False) }
          || { simplifile.is_file(destination) |> result.unwrap(False) }
        case exists {
          True ->
            simplifile.rename(destination, backup <> "/" <> name)
            |> result.map(fn(_) { [#(name, destination), ..moved] })
            |> result.replace_error("Cannot preserve old release asset")
          _ -> Ok(moved)
        }
      }
      case prepared {
        Error(message) -> Error(#(message, moved, installed))
        Ok(moved) ->
          case simplifile.rename(stage <> "/" <> name, destination) {
            Error(_) ->
              Error(#(
                "Cannot install candidate release asset: " <> name,
                moved,
                installed,
              ))
            Ok(_) ->
              swap(rest, stage, backup, moved, [
                #(name, destination),
                ..installed
              ])
          }
      }
    }
  }
}

fn rollback(
  installation: Installation,
  stage: String,
  backup: String,
  agent_bytes: BitArray,
  moved: Swapped,
  installed: Swapped,
  effect: Effects,
  failure: String,
) -> Result(json.Json, String) {
  let stopped = case stop_service(installation, effect) {
    Ok(_) -> Ok(Nil)
    Error(_) ->
      case effect.run(["launchctl", "print", installation.target], 10_000) {
        Error(_) -> Ok(Nil)
        Ok(_) -> Error("Candidate could not stop; rollback backup preserved")
      }
  }
  use _ <- result.try(stopped)
  let failed = platform.dirname(stage) <> "/failed-candidate"
  use _ <- result.try(system.private_directory(failed))
  use _ <- result.try(
    list.try_each(installed, fn(item) {
      simplifile.rename(item.1, failed <> "/" <> item.0)
      |> result.replace_error("Cannot preserve failed candidate")
    }),
  )
  use _ <- result.try(
    list.try_each(moved, fn(item) {
      simplifile.rename(backup <> "/" <> item.0, item.1)
      |> result.replace_error("Cannot restore previous release asset")
    }),
  )
  let database = checks.env(installation, "DB_PATH", "")
  use _ <- result.try(
    case
      simplifile.is_file(backup <> "/database.sqlite3") |> result.unwrap(False)
    {
      False -> Ok(Nil)
      True -> {
        use _ <- result.try(
          list.try_each(["", "-wal", "-shm"], fn(suffix) {
            case
              simplifile.is_file(database <> suffix) |> result.unwrap(False)
            {
              False -> Ok(Nil)
              True ->
                simplifile.rename(
                  database <> suffix,
                  failed <> "/database.sqlite3" <> suffix,
                )
                |> result.replace_error("Cannot preserve failed database")
            }
          }),
        )
        system.copy_tree(backup <> "/database.sqlite3", database)
      }
    },
  )
  use _ <- result.try(system.atomic_write_bits(installation.agent, agent_bytes))
  use _ <- result.try(start_service(installation, effect))
  use _ <- result.try(effect.health(installation))
  Error(failure)
}
