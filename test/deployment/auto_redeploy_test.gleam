import deployment/auto_redeploy
import deployment/checks
import deployment/support
import gleam/dict
import gleam/json
import gleam/list
import gleam/string
import gleeunit/should
import simplifile

pub fn active_poll_defers_without_fetch_or_restart_test() {
  support.with_directory(fn(root) {
    let installation =
      checks.Installation(root <> "/agent", root, dict.new(), "test-only")
    let calls = support.state([])
    let effects =
      auto_redeploy.Effects(
        run: fn(args, _, _) {
          support.update(calls, fn(previous) {
            #(list.append(previous, [args]), Ok(""))
          })
        },
        ci: fn(_, _) { panic as "CI must not run during a poll" },
        health: fn(_) {
          Ok(checks.Health("ok", "connected", "responsive", "running"))
        },
      )
    let assert Ok(value) = auto_redeploy.once(installation, effects)
    string.contains(json.to_string(value), "deferred") |> should.be_true
    support.value(calls) |> should.equal([["launchctl", "print", "test-only"]])
  })
}

fn updater_case(
  root: String,
  current: String,
  accepted: Bool,
) -> #(Result(json.Json, String), List(List(String)), List(String)) {
  let installation =
    checks.Installation(root <> "/agent", root, dict.new(), "test-only")
  let assert Ok(_) =
    simplifile.create_directory_all(root <> "/deployment-source")
  support.write(
    root <> "/RELEASE.json",
    json.to_string(json.object([#("commit", json.string(current))])),
  )
  let calls = support.state([])
  let revisions = support.state([])
  let effects =
    auto_redeploy.Effects(
      run: fn(args, _, _) {
        support.update(calls, fn(previous) {
          #(
            list.append(previous, [args]),
            Ok(case args {
              ["git", "rev-parse", ..] -> "new"
              _ -> ""
            }),
          )
        })
      },
      ci: fn(_, revision) {
        support.update(revisions, fn(previous) {
          #(list.append(previous, [revision]), case accepted {
            True -> Ok("passed")
            False -> Error("CI pending")
          })
        })
      },
      health: fn(_) {
        Ok(checks.Health("ok", "connected", "responsive", "healthy"))
      },
    )
  let result = auto_redeploy.once(installation, effects)
  #(result, support.value(calls), support.value(revisions))
}

pub fn pending_ci_never_checks_out_or_executes_candidate_test() {
  support.with_directory(fn(root) {
    let #(result, calls, _) = updater_case(root, "old", False)
    result |> should.equal(Error("CI pending"))
    list.any(calls, fn(args) {
      case args {
        ["git", "checkout", ..] | ["gleam", ..] -> True
        _ -> False
      }
    })
    |> should.be_false
  })
}

pub fn approved_commit_checked_out_before_deployer_test() {
  support.with_directory(fn(root) {
    let #(result, calls, revisions) = updater_case(root, "old", True)
    result |> should.be_ok
    revisions |> should.equal(["new"])
    let last = list.reverse(calls)
    let assert [run, checkout, ..] = last
    checkout |> should.equal(["git", "checkout", "--detach", "new"])
    list.take(run, 4)
    |> should.equal(["gleam", "run", "-m", "macos_deploy_cli"])
    list.contains(run, "--wait-idle") |> should.be_true
  })
}

pub fn unchanged_commit_never_deploys_test() {
  support.with_directory(fn(root) {
    let #(result, calls, revisions) = updater_case(root, "new", False)
    result |> should.be_ok
    list.length(calls) |> should.equal(3)
    revisions |> should.equal([])
  })
}
