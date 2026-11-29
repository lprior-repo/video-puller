import deployment/support
import gleeunit/should
import tooling/system

pub fn deployment_lock_excludes_concurrent_runs_and_releases_test() {
  support.with_directory(fn(root) {
    let path = root <> "/.lock"
    let assert Ok(lock) = system.acquire_lock(path)
    system.protect(fn() { system.acquire_lock(path) |> should.be_error }, fn() {
      system.release_lock(lock)
    })
    let assert Ok(lock) = reacquire(path, system.monotonic_ms() + 1000)
    system.release_lock(lock)
  })
}

fn reacquire(path: String, deadline: Int) -> Result(system.Lock, String) {
  case system.acquire_lock(path) {
    Ok(lock) -> Ok(lock)
    Error(error) ->
      case system.monotonic_ms() >= deadline {
        True -> Error(error)
        False -> {
          system.sleep(10)
          reacquire(path, deadline)
        }
      }
  }
}
