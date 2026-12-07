/// Web Server
///
/// Starts and configures the Wisp HTTP server.
/// Integrates with the application's database connection.
import core/subscription_manager.{type SubscriptionMessage}
import envoy
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{type Option}
import gleam/otp/actor
import gleam/otp/static_supervisor.{type Supervisor}
import gleam/otp/supervision
import gleam/string
import infra/db.{type Db}
import mist
import web/middleware
import web/router
import wisp
import wisp/wisp_mist

/// Start the web server
pub fn start(db: Db) -> Result(Nil, String) {
  start_with_subscription(db, option.None)
}

/// Start the web server with subscription manager
pub fn start_with_subscription(
  db: Db,
  subscription_manager: Option(Subject(SubscriptionMessage)),
) -> Result(Nil, String) {
  // Get configuration from environment
  let port = get_env_int("PORT", 8080)
  let host = get_env_string("HOST", "127.0.0.1")
  let static_dir = get_env_string("STATIC_DIR", "./priv/static")
  let output_dir = get_env_string("OUTPUT_DIR", "./downloads")
  let secret_key = get_env_string("SECRET_KEY", generate_secret_key())

  // Configure Wisp
  wisp.configure_logger()

  // Create request context with or without subscription manager
  let ctx = case subscription_manager {
    option.Some(manager) ->
      middleware.new_context_with_subscription(
        db,
        static_dir,
        output_dir,
        manager,
      )
    option.None -> middleware.new_context(db, static_dir, output_dir)
  }

  // Create the request handler
  let handler = fn(req) { router.handle_request(req, ctx) }

  io.println("🌐 Starting web server on port " <> int.to_string(port))

  // Start the HTTP server with Mist
  case
    wisp_mist.handler(handler, secret_key)
    |> mist.new
    |> mist.port(port)
    |> mist.bind(host)
    |> mist.start
  {
    Ok(_) -> {
      io.println(
        "✅ Web server started at http://localhost:" <> int.to_string(port),
      )
      Ok(Nil)
    }
    Error(_err) -> {
      io.println("❌ Failed to start web server")
      Error("Failed to start web server")
    }
  }
}

/// Create the HTTP server as a restartable OTP supervisor child.
pub fn supervised(
  db: Db,
  subscription_manager: Subject(SubscriptionMessage),
) -> supervision.ChildSpecification(Supervisor) {
  supervision.supervisor(fn() { start_supervised(db, subscription_manager) })
}

/// Start Mist and return its actual supervisor handle to the parent tree.
pub fn start_supervised(
  db: Db,
  subscription_manager: Subject(SubscriptionMessage),
) -> Result(actor.Started(Supervisor), actor.StartError) {
  let port = get_env_int("PORT", 8080)
  let host = get_env_string("HOST", "127.0.0.1")
  let static_dir = get_env_string("STATIC_DIR", "./priv/static")
  let output_dir = get_env_string("OUTPUT_DIR", "./downloads")
  let secret_key = get_env_string("SECRET_KEY", generate_secret_key())
  wisp.configure_logger()
  let ctx =
    middleware.new_context_with_subscription(
      db,
      static_dir,
      output_dir,
      subscription_manager,
    )
  let handler = fn(req) { router.handle_request(req, ctx) }
  io.println("🌐 Starting web server on port " <> int.to_string(port))
  wisp_mist.handler(handler, secret_key)
  |> mist.new
  |> mist.port(port)
  |> mist.bind(host)
  |> mist.start
}

/// Get string from environment with default fallback
fn get_env_string(key: String, default: String) -> String {
  case envoy.get(key) {
    Ok(value) -> value
    Error(_) -> default
  }
}

/// Get integer from environment with default fallback
fn get_env_int(key: String, default: Int) -> Int {
  case envoy.get(key) {
    Ok(value) ->
      case int.parse(value) {
        Ok(n) -> n
        Error(_) -> default
      }
    Error(_) -> default
  }
}

/// Generate a random secret key for Wisp sessions
fn generate_secret_key() -> String {
  // Generate 32 random bytes and convert to hex
  let bytes = crypto_strong_rand_bytes(32)
  bytes_to_hex(bytes)
}

@external(erlang, "crypto", "strong_rand_bytes")
fn crypto_strong_rand_bytes(n: Int) -> BitArray

/// Convert bytes to hex string
fn bytes_to_hex(bytes: BitArray) -> String {
  bytes
  |> binary_to_hex_list
  |> list.map(int_to_hex_char)
  |> string.concat
}

@external(erlang, "binary", "bin_to_list")
fn binary_to_hex_list(bytes: BitArray) -> List(Int)

fn int_to_hex_char(n: Int) -> String {
  let high = n / 16
  let low = n % 16
  hex_digit(high) <> hex_digit(low)
}

fn hex_digit(n: Int) -> String {
  case n {
    0 -> "0"
    1 -> "1"
    2 -> "2"
    3 -> "3"
    4 -> "4"
    5 -> "5"
    6 -> "6"
    7 -> "7"
    8 -> "8"
    9 -> "9"
    10 -> "a"
    11 -> "b"
    12 -> "c"
    13 -> "d"
    14 -> "e"
    _ -> "f"
  }
}
