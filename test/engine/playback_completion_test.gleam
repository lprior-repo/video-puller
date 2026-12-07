import engine/playback_completion.{Playback}
import gleam/dict
import gleam/list
import gleeunit/should
import infra/plex_playback

fn playback(position: Int, playing: Bool) -> playback_completion.Playback {
  Playback("session", 1, 4, "/managed/episode.mp4", 10_000, position, playing)
}

pub fn continuous_observation_reaches_the_end_test() {
  let #(samples, paths) =
    list.fold(list.range(0, 10), #(dict.new(), []), fn(state, tick) {
      playback_completion.observe(
        state.0,
        [playback(tick * 1000, True)],
        tick * 1000,
      )
    })
  paths |> should.equal(["/managed/episode.mp4"])
  dict.size(samples) |> should.equal(1)
}

pub fn resuming_near_the_end_and_forward_seeks_do_not_count_test() {
  let #(started, _) =
    playback_completion.observe(dict.new(), [playback(0, True)], 0)
  let #(after_seek, seen) =
    playback_completion.observe(started, [playback(10_000, True)], 1000)
  seen |> should.equal([])
  dict.size(after_seek) |> should.equal(0)
  let #(_, seen) =
    playback_completion.observe(dict.new(), [playback(10_000, True)], 11_000)
  seen |> should.equal([])
}

pub fn a_lost_sample_or_stopped_playback_disqualifies_completion_test() {
  let #(state, _) =
    playback_completion.observe(dict.new(), [playback(0, True)], 0)
  let #(_, seen) =
    playback_completion.observe(state, [playback(10_000, True)], 10_000)
  seen |> should.equal([])
  let #(state, _) =
    playback_completion.observe(state, [playback(1000, False)], 1000)
  let #(_, seen) =
    playback_completion.observe(state, [playback(10_000, True)], 2000)
  seen |> should.equal([])
}

pub fn plex_scrobble_flag_does_not_participate_in_observation_test() {
  let body =
    "{\"MediaContainer\":{\"size\":1,\"Metadata\":[{\"sessionKey\":\"session\",\"User\":{\"id\":1},\"librarySectionID\":4,\"duration\":10000,\"viewOffset\":9000,\"viewCount\":1,\"Player\":{\"state\":\"playing\"},\"Media\":[{\"Part\":[{\"file\":\"/managed/episode.mp4\"}]}]}]}}"
  let rows = plex_playback.parse(body) |> should.be_ok
  rows |> should.equal([playback(9000, True)])
  let #(_, seen) = playback_completion.observe(dict.new(), rows, 9000)
  seen |> should.equal([])
}
