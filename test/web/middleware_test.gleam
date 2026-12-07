import gleam/http
import gleeunit/should
import web/middleware
import wisp
import wisp/simulate

pub fn same_origin_local_post_reaches_handler_test() {
  let response =
    simulate.request(http.Post, "/settings")
    |> simulate.header("host", "127.0.0.1:8080")
    |> simulate.header("origin", "http://127.0.0.1:8080")
    |> middleware.protect_request(fn(_) { wisp.response(204) })
  response.status |> should.equal(204)
}

pub fn foreign_browser_post_never_reaches_handler_test() {
  let response =
    simulate.request(http.Post, "/settings")
    |> simulate.header("host", "127.0.0.1:8080")
    |> simulate.header("origin", "https://untrusted.example")
    |> middleware.protect_request(fn(_) {
      panic as "Rejected request reached handler"
    })
  response.status |> should.equal(400)
}

pub fn rebinding_host_never_reaches_handler_test() {
  let response =
    simulate.request(http.Get, "/health")
    |> simulate.header("host", "untrusted.example:8080")
    |> middleware.protect_request(fn(_) {
      panic as "Rebinding host reached handler"
    })
  response.status |> should.equal(403)
}

pub fn browser_cross_site_request_is_rejected_test() {
  let response =
    simulate.request(http.Get, "/health")
    |> simulate.header("host", "localhost:8080")
    |> simulate.header("sec-fetch-site", "cross-site")
    |> middleware.protect_request(fn(_) {
      panic as "Cross-site request reached handler"
    })
  response.status |> should.equal(403)
}
