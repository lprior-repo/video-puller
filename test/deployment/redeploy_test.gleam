import deployment/checks
import deployment/plist
import deployment/redeploy
import deployment/support
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/json
import gleam/list
import gleam/string
import gleeunit/should
import infra/db
import simplifile
import sqlight
import tooling/system

type State {
  State(
    actions: List(List(String)),
    loaded: Bool,
    health_calls: Int,
    clock: Int,
  )
}

type Fixture {
  Fixture(
    installation: checks.Installation,
    stage: String,
    agent: String,
    database: String,
    state: process.Subject(State),
    effects: redeploy.Effects,
  )
}

pub fn plist_reads_dictionaries_with_real_values_test() {
  let xml =
    plist.document([
      #("fraction", "<real>0.75</real>"),
      #("whole", "<real>1200</real>"),
      #("sample", plist.string_value("test")),
    ])
  let assert Ok(properties) = plist.decode(xml)
  let decoder = {
    use fraction <- decode.field("fraction", decode.float)
    use whole <- decode.field("whole", decode.float)
    use sample <- decode.field("sample", decode.string)
    decode.success(#(fraction, whole, sample))
  }
  json.parse(json.to_string(properties), decoder)
  |> should.equal(Ok(#(0.75, 1200.0, "test")))
}

fn fixture(root: String) -> Fixture {
  let app = root <> "/app"
  let database = root <> "/media/video.db"
  support.write(database, "")
  let assert Ok(connection) = db.connect(database)
  let assert Ok(_) =
    db.exec_raw(
      connection,
      "create table settings (enabled integer); insert into settings values (1)",
    )
  let assert Ok(_) = db.close(connection)
  let environment = [
    #("DB_PATH", database),
    #("DATA_DIR", root <> "/media"),
    #("YOUTUBE_COOKIE_FILE", root <> "/private.cookies.txt"),
    #("YOUTUBE_SESSION_BROWSER", "chrome"),
    #("SUBSCRIPTION_BACKFILL", "false"),
    #("STORAGE_VOLUME_UUID", "keep-current-uuid"),
    #("CUSTOM_SETTING", "must survive"),
  ]
  let agent = root <> "/agent.plist"
  let document =
    plist.document([
      #("Label", plist.string_value("local.video-puller")),
      #("WorkingDirectory", plist.string_value(app)),
      #("KeepAlive", "<true/>"),
      #(
        "ProgramArguments",
        plist.strings([app <> "/build/erlang-shipment/entrypoint.sh", "run"]),
      ),
      #("EnvironmentVariables", plist.string_dictionary(environment)),
    ])
  support.write(agent, document)
  let assert Ok(installation) = checks.read_installation(agent)
  let stage = root <> "/transaction/staged"
  list.each(redeploy.entries(app), fn(item) {
    case item.0 {
      "shipment" | "priv" -> {
        support.write(stage <> "/" <> item.0 <> "/version.txt", "new")
        support.write(item.1 <> "/version.txt", "old")
      }
      _ -> {
        support.write(stage <> "/" <> item.0, "new")
        support.write(item.1, "old")
      }
    }
  })
  let state = support.state(State([], True, 0, 0))
  let effects =
    redeploy.Effects(
      run: fn(args, _) {
        support.update(state, fn(previous) {
          let updated =
            State(..previous, actions: list.append(previous.actions, [args]))
          case args {
            ["launchctl", "bootout", ..] -> #(
              State(..updated, loaded: False),
              Ok(""),
            )
            ["launchctl", "bootstrap", ..] -> #(
              State(..updated, loaded: True),
              Ok(""),
            )
            ["launchctl", "print", ..] -> #(updated, case previous.loaded {
              True -> Ok("loaded")
              False -> Error("No such service")
            })
            _ -> panic as "Unexpected external command"
          }
        })
      },
      health: fn(_) {
        support.update(state, fn(previous) {
          #(
            State(..previous, health_calls: previous.health_calls + 1),
            Ok(checks.Health("ok", "connected", "responsive", "healthy")),
          )
        })
      },
      plex: fn(_) { Ok(json.object([#("reachable", json.bool(True))])) },
      now: fn() { support.value(state).clock },
      pause: fn(ms) {
        support.update(state, fn(previous) {
          #(State(..previous, clock: previous.clock + ms), Nil)
        })
      },
    )
  Fixture(installation, stage, document, database, state, effects)
}

fn query(path: String, sql: String) -> List(Int) {
  let assert Ok(connection) = db.connect(path)
  system.protect(
    fn() {
      let assert Ok(rows) =
        sqlight.query(sql, connection, [], decode.at([0], decode.int))
      rows
    },
    fn() {
      let _ = db.close(connection)
      Nil
    },
  )
}

fn update_database(path: String, sql: String) -> Nil {
  let assert Ok(connection) = db.connect(path)
  let assert Ok(_) = db.exec_raw(connection, sql)
  let assert Ok(_) = db.close(connection)
  Nil
}

fn old_restored(value: Fixture) -> Nil {
  list.each(redeploy.entries(value.installation.app), fn(item) {
    support.read(case item.0 {
      "shipment" | "priv" -> item.1 <> "/version.txt"
      _ -> item.1
    })
    |> should.equal("old")
  })
  support.read(value.installation.agent) |> should.equal(value.agent)
  query(value.database, "select enabled from settings") |> should.equal([1])
}

pub fn successful_activation_preserves_settings_and_database_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let assert Ok(result) =
      redeploy.activate(
        value.installation,
        value.stage,
        "new-sha",
        value.effects,
      )
    support.read(value.installation.agent) |> should.equal(value.agent)
    support.read(value.installation.app <> "/build/erlang-shipment/version.txt")
    |> should.equal("new")
    let assert Ok(backup) =
      json.parse(
        json.to_string(result),
        decode.at(["rollback_directory"], decode.string),
      )
    query(backup <> "/database.sqlite3", "select enabled from settings")
    |> should.equal([1])
    system.file_mode(backup <> "/database.sqlite3") |> should.equal(Ok(384))
  })
}

pub fn live_wal_snapshot_is_a_standalone_database_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let assert Ok(writer) = db.connect(value.database)
    system.protect(
      fn() {
        let assert Ok(_) =
          db.exec_raw(
            writer,
            "pragma journal_mode=wal; update settings set enabled=7",
          )
        let assert Ok(_) =
          redeploy.activate(
            value.installation,
            value.stage,
            "new-sha",
            value.effects,
          )
        let copied = root <> "/portable.db"
        let assert Ok(_) =
          simplifile.copy_file(
            root <> "/transaction/rollback/database.sqlite3",
            copied,
          )
        query(copied, "select enabled from settings") |> should.equal([7])
      },
      fn() {
        let _ = db.close(writer)
        Nil
      },
    )
  })
}

pub fn closed_wal_snapshot_does_not_create_missing_source_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    update_database(
      value.database,
      "pragma journal_mode=wal; update settings set enabled=9; pragma wal_checkpoint(TRUNCATE)",
    )
    let _ =
      simplifile.delete_all([value.database <> "-wal", value.database <> "-shm"])
    let assert Ok(_) =
      redeploy.activate(
        value.installation,
        value.stage,
        "new-sha",
        value.effects,
      )
    query(
      root <> "/transaction/rollback/database.sqlite3",
      "select enabled from settings",
    )
    |> should.equal([9])
    query(value.database, "select enabled from settings") |> should.equal([9])
    redeploy.snapshot_database(
      root <> "/missing.db",
      root <> "/missing-copy.db",
    )
    |> should.equal(Ok(Nil))
    simplifile.is_file(root <> "/missing.db") |> should.equal(Ok(False))
  })
}

pub fn plex_failure_restores_old_code_database_and_agent_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let effect =
      redeploy.Effects(..value.effects, plex: fn(_) {
        update_database(value.database, "update settings set enabled=0")
        Error("Plex stream failed")
      })
    redeploy.activate(value.installation, value.stage, "new-sha", effect)
    |> should.equal(Error("Plex stream failed"))
    old_restored(value)
  })
}

pub fn startup_failure_checks_restored_service_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let effect =
      redeploy.Effects(..value.effects, health: fn(installation) {
        case support.value(value.state).health_calls {
          0 -> {
            support.update(value.state, fn(s) {
              #(State(..s, health_calls: 1), Nil)
            })
            Error("candidate unhealthy")
          }
          _ -> value.effects.health(installation)
        }
      })
    redeploy.activate(value.installation, value.stage, "new-sha", effect)
    |> should.equal(Error("candidate unhealthy"))
    old_restored(value)
    support.value(value.state).health_calls |> should.equal(2)
  })
}

pub fn stop_failure_never_replaces_code_or_database_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let effect =
      redeploy.Effects(..value.effects, run: fn(_, _) {
        Error("job did not stop")
      })
    redeploy.activate(value.installation, value.stage, "new-sha", effect)
    |> should.equal(Error("job did not stop"))
    old_restored(value)
  })
}

pub fn missing_candidate_restores_already_swapped_assets_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let assert Ok(_) = simplifile.delete(value.stage <> "/priv")
    redeploy.activate(value.installation, value.stage, "new-sha", value.effects)
    |> should.be_error
    old_restored(value)
  })
}

pub fn incompatible_launchagent_rejected_before_commands_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    support.write(
      value.installation.agent,
      string.replace(
        value.agent,
        root <> "/app/build/erlang-shipment/entrypoint.sh",
        "/unrelated/program",
      ),
    )
    checks.read_installation(value.installation.agent) |> should.be_error
    support.value(value.state).actions |> should.equal([])
  })
}

pub fn launchd_stop_waits_and_bootstrap_retries_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let probes = support.state(0)
    let stop =
      redeploy.Effects(..value.effects, run: fn(args, _) {
        case args {
          [_, "print", ..] ->
            support.update(probes, fn(count) {
              #(count + 1, case count < 2 {
                True -> Ok("loaded")
                False -> Error("unloaded")
              })
            })
          _ -> Ok("")
        }
      })
    redeploy.stop_service(value.installation, stop) |> should.equal(Ok(Nil))
    support.value(value.state).clock |> should.equal(1000)
    let starts = support.state(0)
    let start =
      redeploy.Effects(..value.effects, run: fn(args, _) {
        case args {
          [_, "bootstrap", ..] ->
            support.update(starts, fn(count) {
              #(count + 1, case count < 2 {
                True -> Error("Bootstrap failed:5")
                False -> Ok("")
              })
            })
          _ -> Error("No service")
        }
      })
    redeploy.start_service(value.installation, start) |> should.equal(Ok(Nil))
    support.value(starts) |> should.equal(3)
    support.value(value.state).clock |> should.equal(2000)
  })
}

pub fn service_timeouts_are_bounded_and_preserve_assets_test() {
  support.with_directory(fn(root) {
    let value = fixture(root)
    let now = support.state(0)
    let expired =
      redeploy.Effects(..value.effects, now: fn() {
        support.update(now, fn(t) { #(t + 46_000, t) })
      })
    redeploy.start_service(value.installation, expired) |> should.be_error
    redeploy.activate(value.installation, value.stage, "new-sha", expired)
    |> should.be_error
    old_restored(value)
    let loaded =
      redeploy.Effects(
        ..value.effects,
        run: fn(args, _) {
          case args {
            [_, "bootstrap", ..] -> Error("already loaded")
            _ -> Ok("loaded")
          }
        },
        pause: fn(_) { panic as "No retry is needed" },
      )
    redeploy.start_service(value.installation, loaded) |> should.equal(Ok(Nil))
  })
}

pub fn ci_requires_exact_main_commit_and_latest_success_test() {
  let good =
    checks.Workflow(
      1,
      "expected",
      "main",
      "push",
      ".github/workflows/test.yml",
      "completed",
      "success",
      "https://example.invalid/run",
    )
  checks.accepted_ci([good], "expected") |> should.equal(Ok(good.url))
  checks.accepted_ci([good], "different") |> should.be_error
  checks.accepted_ci(
    [
      good,
      checks.Workflow(..good, id: 2, status: "in_progress", conclusion: ""),
    ],
    "expected",
  )
  |> should.be_error
  checks.accepted_ci(
    [checks.Workflow(..good, event: "pull_request")],
    "expected",
  )
  |> should.be_error
}
