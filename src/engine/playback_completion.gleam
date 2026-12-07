/// Verify a continuous playback session using the server's reported media
/// positions. No history flag, seek, or interrupted observation proves a view.
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{None, Some}

pub type Playback {
  Playback(
    session: String,
    account: Int,
    section: Int,
    path: String,
    duration: Int,
    position: Int,
    playing: Bool,
  )
}

pub type Progress {
  Progress(playback: Playback, last_advance: Int, last_sample: Int)
}

pub fn observe(
  previous: Dict(String, Progress),
  sessions: List(Playback),
  now: Int,
) -> #(Dict(String, Progress), List(String)) {
  list.fold(sessions, #(dict.new(), []), fn(state, playback) {
    case next(dict.get(previous, playback.session), playback, now) {
      None -> state
      Some(progress) -> #(
        dict.insert(state.0, playback.session, progress),
        case reaches_end(progress.playback) {
          True -> [playback.path, ..state.1]
          False -> state.1
        },
      )
    }
  })
}

fn next(previous: Result(Progress, Nil), current: Playback, now: Int) {
  case previous {
    Ok(progress)
      if current.path == progress.playback.path
      && current.account == progress.playback.account
      && current.section == progress.playback.section
      && current.duration == progress.playback.duration
      && now >= progress.last_sample
      && now - progress.last_sample <= 3000
    -> advance(progress, current, now)
    _ -> start(current, now)
  }
}

fn start(current: Playback, now: Int) {
  case
    current.playing
    && current.duration > 0
    && current.position >= 0
    && current.position <= tolerance(current.duration)
  {
    True -> Some(Progress(current, now, now))
    False -> None
  }
}

fn advance(progress: Progress, current: Playback, now: Int) {
  let delta = current.position - progress.playback.position
  case delta {
    0 ->
      Some(Progress(
        current,
        case current.playing && progress.playback.playing {
          True -> progress.last_advance
          False -> now
        },
        now,
      ))
    _
      if delta > 0
      && current.playing
      && progress.playback.playing
      && now - progress.last_advance <= 12_000
      && delta <= now - progress.last_advance + 750
    -> Some(Progress(current, now, now))
    _ -> start(current, now)
  }
}

fn tolerance(duration: Int) -> Int {
  int.min(1000, duration / 100)
}

fn reaches_end(current: Playback) -> Bool {
  current.playing
  && current.position > 0
  && current.position >= current.duration - tolerance(current.duration)
  && current.position <= current.duration
}
