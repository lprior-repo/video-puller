/// A bounded BEAM worker pool sharing one deadline across all channels.
import gleam/erlang/process.{type Pid, type Subject}
import gleam/int
import gleam/list

pub fn run(
  jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
) -> List(Result(value, String)) {
  run_with_stop(jobs, workers, timeout_ms, execute, finished, fn(_) { False })
}

/// Stop dispatch and drain in-flight work when a shared upstream failure is
/// detected. The callback still receives every completed result.
pub fn run_with_stop(
  jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
  stop: fn(Result(value, String)) -> Bool,
) -> List(Result(value, String)) {
  run_controlled(jobs, workers, timeout_ms, execute, finished, stop, fn() {
    True
  })
}

fn run_controlled(
  jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
  stop: fn(Result(value, String)) -> Bool,
  allow_dispatch: fn() -> Bool,
) -> List(Result(value, String)) {
  let subject = process.new_subject()
  let pending = list.index_map(jobs, fn(job, index) { #(index, job) })
  let deadline = now() + timeout_ms
  dispatch(
    pending,
    [],
    [],
    subject,
    int.max(workers, 1),
    deadline,
    execute,
    finished,
    stop,
    allow_dispatch,
  )
}

/// Run overlap-prone sources one at a time, then run independent channel
/// endpoints concurrently. Both stages consume one shared deadline.
pub fn run_ordered(
  serial_jobs: List(job),
  parallel_jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
) -> List(Result(value, String)) {
  run_ordered_with_stop(
    serial_jobs,
    parallel_jobs,
    workers,
    timeout_ms,
    execute,
    finished,
    fn(_) { False },
  )
}

pub fn run_ordered_with_stop(
  serial_jobs: List(job),
  parallel_jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
  stop: fn(Result(value, String)) -> Bool,
) -> List(Result(value, String)) {
  run_ordered_until(
    serial_jobs,
    parallel_jobs,
    workers,
    timeout_ms,
    execute,
    finished,
    stop,
    fn() { True },
  )
}

/// Stop launching new jobs at a checkpoint and wait for active jobs to finish.
pub fn run_ordered_until(
  serial_jobs: List(job),
  parallel_jobs: List(job),
  workers: Int,
  timeout_ms: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
  stop: fn(Result(value, String)) -> Bool,
  allow_dispatch: fn() -> Bool,
) -> List(Result(value, String)) {
  let started = now()
  let serial =
    run_controlled(
      serial_jobs,
      1,
      timeout_ms,
      execute,
      finished,
      stop,
      allow_dispatch,
    )
  let elapsed = now() - started
  let remaining = int.max(timeout_ms - elapsed, 0)
  case !allow_dispatch() || list.any(serial, stop) {
    True -> serial
    False ->
      list.append(
        serial,
        run_controlled(
          parallel_jobs,
          workers,
          remaining,
          execute,
          finished,
          stop,
          allow_dispatch,
        ),
      )
  }
}

fn dispatch(
  pending: List(#(Int, job)),
  running: List(#(Int, Pid)),
  outcomes: List(Result(value, String)),
  subject: Subject(#(Int, Result(value, String))),
  workers: Int,
  deadline: Int,
  execute: fn(job, Int) -> Result(value, String),
  finished: fn(Result(value, String)) -> Nil,
  stop: fn(Result(value, String)) -> Bool,
  allow_dispatch: fn() -> Bool,
) -> List(Result(value, String)) {
  let remaining = deadline - now()
  case
    remaining > 0,
    pending,
    list.length(running) < workers,
    allow_dispatch()
  {
    True, [#(index, job), ..rest], True, True -> {
      let pid =
        process.spawn(fn() {
          process.send(subject, #(
            index,
            execute(job, int.max(deadline - now(), 1)),
          ))
        })
      dispatch(
        rest,
        [#(index, pid), ..running],
        outcomes,
        subject,
        workers,
        deadline,
        execute,
        finished,
        stop,
        allow_dispatch,
      )
    }
    _, [], _, _ if running == [] -> list.reverse(outcomes)
    True, _, _, False if running == [] -> list.reverse(outcomes)
    False, _, _, _ -> {
      list.each(running, fn(worker) {
        process.unlink(worker.1)
        stop_worker(worker.1)
      })
      list.reverse([
        Error("parallel subscription deadline exceeded"),
        ..outcomes
      ])
    }
    _, _, _, _ -> {
      case process.receive(subject, remaining) {
        Ok(#(index, outcome)) -> {
          finished(outcome)
          let active = list.filter(running, fn(worker) { worker.0 != index })
          case stop(outcome) {
            True -> {
              list.each(active, fn(worker) {
                process.unlink(worker.1)
                stop_worker(worker.1)
              })
              list.reverse([outcome, ..outcomes])
            }
            False ->
              dispatch(
                pending,
                active,
                [outcome, ..outcomes],
                subject,
                workers,
                deadline,
                execute,
                finished,
                stop,
                allow_dispatch,
              )
          }
        }
        Error(_) ->
          dispatch(
            pending,
            running,
            outcomes,
            subject,
            workers,
            deadline,
            execute,
            finished,
            stop,
            allow_dispatch,
          )
      }
    }
  }
}

@external(erlang, "subscription_manager_ffi", "stop_worker")
fn stop_worker(pid: Pid) -> Nil

type TimeUnit {
  Millisecond
}

@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: TimeUnit) -> Int

fn now() -> Int {
  monotonic_time(Millisecond)
}
