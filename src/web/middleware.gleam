/// Wisp Middleware Stack
///
/// Provides the HTTP middleware stack for the web application.
/// Handles logging, static files, and request processing.
import core/subscription_manager.{type SubscriptionMessage}
import envoy
import gleam/erlang/process.{type Subject}
import gleam/http/request
import gleam/list
import gleam/option.{type Option}
import gleam/result
import gleam/string
import infra/db.{type Db}
import wisp.{type Request, type Response}

/// Application context passed to handlers
pub type Context {
  Context(
    db: Db,
    static_directory: String,
    output_directory: String,
    subscription_manager: Option(Subject(SubscriptionMessage)),
  )
}

/// Create a new context with database connection and static directory
pub fn new_context(
  db: Db,
  static_directory: String,
  output_directory: String,
) -> Context {
  Context(
    db: db,
    static_directory: static_directory,
    output_directory: output_directory,
    subscription_manager: option.None,
  )
}

/// Create a context with subscription manager
pub fn new_context_with_subscription(
  db: Db,
  static_directory: String,
  output_directory: String,
  subscription_manager: Subject(SubscriptionMessage),
) -> Context {
  Context(
    db: db,
    static_directory: static_directory,
    output_directory: output_directory,
    subscription_manager: option.Some(subscription_manager),
  )
}

/// Main middleware stack
/// Applies logging, rescue, and static file serving
pub fn middleware(
  req: Request,
  ctx: Context,
  handler: fn(Request) -> Response,
) -> Response {
  let req = wisp.method_override(req)
  use <- wisp.log_request(req)
  use <- wisp.rescue_crashes
  use req <- protect_request(req)
  use req <- wisp.handle_head(req)

  // Serve static files under /static prefix
  use <- wisp.serve_static(req, under: "/static", from: ctx.static_directory)

  // Otherwise, run the handler
  handler(req)
}

/// Only the configured host may address the personal administration UI.
/// The Host check prevents a hostile web origin from rebinding to localhost;
/// Origin/Referer validation then protects state-changing browser requests.
pub fn protect_request(
  req: Request,
  next: fn(Request) -> Response,
) -> Response {
  let host = envoy.get("HOST") |> result.unwrap("127.0.0.1")
  let port = envoy.get("PORT") |> result.unwrap("8080")
  let configured = envoy.get("ALLOWED_HOSTS") |> result.unwrap(host)
  let allowed =
    ["127.0.0.1", "localhost", ..string.split(configured, ",")]
    |> list.map(string.trim)
    |> list.filter(fn(name) { name != "" && name != "0.0.0.0" && name != "::" })
  let host_matches = case request.get_header(req, "host") {
    Error(_) -> False
    Ok(authority) ->
      list.any(allowed, fn(name) {
        let authority = string.lowercase(authority)
        let name = string.lowercase(name)
        authority == name || authority == name <> ":" <> port
      })
  }
  case host_matches, request.get_header(req, "sec-fetch-site") {
    False, _ | _, Ok("cross-site") ->
      wisp.response(403) |> wisp.string_body("Request origin is not allowed")
    True, _ -> wisp.csrf_known_header_protection(req, next)
  }
}

/// Create a JSON response with the given status and body
pub fn json_response(status: Int, body: String) -> Response {
  wisp.response(status)
  |> wisp.set_header("content-type", "application/json")
  |> wisp.string_body(body)
}

/// Create an HTML response with the given status and body
pub fn html_response(status: Int, body: String) -> Response {
  wisp.response(status)
  |> wisp.set_header("content-type", "text/html; charset=utf-8")
  |> wisp.string_body(body)
}

/// Create a redirect response
pub fn redirect(to location: String) -> Response {
  wisp.redirect(to: location)
}
