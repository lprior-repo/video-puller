import engine/subscription_pool
import engine/update_checkpoint
import gleam/erlang/process
import gleam/list
import gleam/time/timestamp
import gleeunit/should
import maintenance/housekeeping
import maintenance/incidents.{Problem}
import simplifile
import tooling/system

pub fn suppresses_transients_and_does_not_repeat_one_incident_test() {
  let problem = Problem("drive", "Media volume unavailable", 100, 1800)
  let seen = incidents.advance([], [problem], 100)
  incidents.pending(seen, [problem], 1899) |> should.equal([])
  let assert [pending] = incidents.pending(seen, [problem], 1900)
  let sent = incidents.delivered(seen, [incidents.id(pending)])
  let changed = Problem("drive", "Media volume UUID differs", 2000, 1800)
  let unchanged = incidents.advance(sent, [changed], 2000)
  incidents.pending(unchanged, [changed], 50_000) |> should.equal([])
  let clear = incidents.advance(unchanged, [], 50_100)
  let reopened =
    incidents.advance(
      clear,
      [Problem("drive", "Media volume unavailable", 50_200, 1800)],
      50_200,
    )
  let assert [new] = incidents.pending(reopened, [changed], 52_000)
  should.not_equal(incidents.id(new), incidents.id(pending))
}

pub fn update_checkpoint_stops_new_work_after_active_job_finishes_test() {
  let signal = process.new_subject()
  let root = "/tmp/video-puller-drain-" <> system.unique()
  simplifile.create_directory(root) |> should.be_ok
  let outcomes =
    subscription_pool.run_ordered_until(
      [],
      [1, 2, 3],
      1,
      6000,
      fn(job, _) {
        process.send(signal, job)
        Ok(job)
      },
      fn(_) { update_checkpoint.hold(root) |> should.be_ok },
      fn(_) { False },
      fn() { !update_checkpoint.active(root) },
    )
  outcomes |> should.equal([Ok(1)])
  process.receive(signal, 100) |> should.equal(Ok(1))
  update_checkpoint.release(root)
  update_checkpoint.active(root) |> should.be_false()
  update_checkpoint.valid_at(1000, 1000) |> should.be_false()
  update_checkpoint.valid_at(1001, 1000) |> should.be_true()
  update_checkpoint.valid_at(99_999, 1000) |> should.be_false()
  system.remove_tree(root) |> should.be_ok
}

pub fn bounded_log_rotation_retains_recent_diagnostics_test() {
  let dir = "/tmp/video-puller-log-" <> system.unique()
  simplifile.create_directory(dir) |> should.be_ok
  let path = dir <> "/app.log"
  simplifile.write(path, "123456789") |> should.be_ok
  housekeeping.rotate(path, 8, 4) |> should.be_ok
  simplifile.read(path) |> should.equal(Ok(""))
  simplifile.read(path <> ".previous") |> should.equal(Ok("6789"))
  simplifile.write(path, "abc") |> should.be_ok
  housekeeping.rotate(path, 8, 4) |> should.be_ok
  simplifile.read(path) |> should.equal(Ok("abc"))
  system.remove_tree(dir) |> should.be_ok
}

pub fn rollout_cleanup_preserves_unowned_folders_and_two_recoverable_releases_test() {
  let root = "/tmp/video-puller-rollouts-" <> system.unique()
  simplifile.create_directory(root) |> should.be_ok
  let revision = "abcdef0123456789abcdef0123456789abcdef01"
  let paths = [
    root <> "/111111111111111111111111-abcdef01",
    root <> "/222222222222222222222222-abcdef01",
    root <> "/333333333333333333333333-abcdef01",
  ]
  list.each(paths, fn(path) {
    simplifile.create_directory(path) |> should.be_ok
    simplifile.write(
      path <> "/result.json",
      "{\"commit\":\"" <> revision <> "\"}",
    )
    |> should.be_ok
  })
  let unknown = root <> "/444444444444444444444444-abcdef01"
  simplifile.create_directory(unknown) |> should.be_ok
  let now = timestamp.to_unix_seconds_and_nanoseconds(timestamp.system_time()).0
  housekeeping.prune_deployments(root, now + 30 * 86_400) |> should.be_ok
  list.count(paths, fn(path) { simplifile.is_directory(path) == Ok(True) })
  |> should.equal(2)
  simplifile.is_directory(unknown) |> should.equal(Ok(True))
  system.remove_tree(root) |> should.be_ok
}
