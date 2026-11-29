import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/json.{type Json}
import gleam/result

/// A line-oriented external driver. Test policy and assertions stay in Gleam.
pub type Driver

@external(erlang, "acceptance_driver_ffi", "start")
pub fn start(
  executable: String,
  arguments: List(String),
  directory: String,
) -> Result(Driver, String)

@external(erlang, "acceptance_driver_ffi", "exchange")
fn exchange(
  driver: Driver,
  request: String,
  timeout_ms: Int,
) -> Result(String, String)

pub fn call(
  driver: Driver,
  request: Json,
  timeout_ms: Int,
) -> Result(Dynamic, String) {
  use response <- result.try(exchange(
    driver,
    json.to_string(request),
    timeout_ms,
  ))
  json.parse(response, decode.dynamic)
  |> result.map_error(fn(_) { "The external driver returned invalid JSON" })
}

@external(erlang, "acceptance_driver_ffi", "stop")
pub fn stop(driver: Driver) -> Nil
