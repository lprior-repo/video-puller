import envoy
import gleam/option.{type Option, None, Some}
import gleam/string

pub type Target {
  Plex
  Jellyfin
}

/// Existing installations retain Plex unless they explicitly choose Jellyfin.
pub fn from_env() -> Result(Target, String) {
  parse(envoy.get("MEDIA_SERVER") |> option.from_result)
}

pub fn parse(value: Option(String)) -> Result(Target, String) {
  case value {
    None -> Ok(Plex)
    Some(value) ->
      case string.lowercase(string.trim(value)) {
        "" | "plex" -> Ok(Plex)
        "jellyfin" -> Ok(Jellyfin)
        _ -> Error("MEDIA_SERVER must be plex or jellyfin")
      }
  }
}

pub fn preset(target: Target) -> String {
  case target {
    Plex -> "Plex TV Show by Date"
    Jellyfin -> "Jellyfin TV Show by Date"
  }
}
