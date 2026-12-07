/// Policy shared by the rolling download window and local age retention.
import envoy
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/time/timestamp

const seconds_per_day = 86_400

/// Complete-window mode only applies to bounded subscriptions.
pub fn enabled(days: Int) -> Bool {
  days > 0
  && list.contains(
    ["true", "1", "yes", "on"],
    envoy.get("SUBSCRIPTION_COMPLETE_WINDOW")
      |> result.unwrap(""),
  )
}

pub fn cutoff(now_seconds: Int, days: Int) -> Int {
  now_seconds - now_seconds % seconds_per_day - days * seconds_per_day
}

pub fn current_bounds(days: Int) -> #(Int, Int) {
  let #(now, _) =
    timestamp.system_time() |> timestamp.to_unix_seconds_and_nanoseconds
  #(cutoff(now, days), now)
}

pub fn includes(bounds: #(Int, Int), upload_date: Option(String)) -> Bool {
  case upload_date {
    Some(date) ->
      case timestamp.parse_rfc3339(date <> "T00:00:00Z") {
        Ok(timestamp) -> {
          let #(seconds, _) =
            timestamp.to_unix_seconds_and_nanoseconds(timestamp)
          seconds >= bounds.0 && seconds <= bounds.1
        }
        Error(_) -> False
      }
    None -> False
  }
}
