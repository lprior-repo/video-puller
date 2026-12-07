/// Playback telemetry from the configured local Plex server.
import engine/playback_completion.{type Playback, Playback}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/result

pub fn sessions() -> Result(List(Playback), String) {
  use body <- result.try(active_sessions_json())
  parse(body)
}

pub fn parse(body: String) -> Result(List(Playback), String) {
  let decoder = {
    use rows <- decode.optional_field(
      "Metadata",
      [],
      decode.list(decode.dynamic),
    )
    decode.success(rows)
  }
  use rows <- result.try(
    json.parse(body, decode.at(["MediaContainer"], decoder))
    |> result.replace_error("Invalid Plex session response"),
  )
  Ok(list.filter_map(rows, parse_session))
}

fn parse_session(row: Dynamic) -> Result(Playback, Nil) {
  let decoder = {
    use session <- decode.field("sessionKey", decode.string)
    use account <- decode.field("User", decode.at(["id"], decode.int))
    use section <- decode.field("librarySectionID", decode.int)
    use duration <- decode.field("duration", decode.int)
    use position <- decode.field("viewOffset", decode.int)
    use state <- decode.field("Player", decode.at(["state"], decode.string))
    use media <- decode.field("Media", decode.list(media_decoder()))
    decode.success(#(
      session,
      account,
      section,
      duration,
      position,
      state,
      media,
    ))
  }
  case decode.run(row, decoder) {
    Ok(#(session, account, section, duration, position, state, [[path]]))
      if session != "" && path != ""
    ->
      Ok(Playback(
        session,
        account,
        section,
        path,
        duration,
        position,
        state == "playing",
      ))
    _ -> Error(Nil)
  }
}

fn media_decoder() -> decode.Decoder(List(String)) {
  decode.at(["Part"], decode.list(decode.at(["file"], decode.string)))
}

@external(erlang, "plex_ffi", "active_sessions_json")
fn active_sessions_json() -> Result(String, String)
