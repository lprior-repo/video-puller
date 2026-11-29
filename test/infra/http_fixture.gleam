/// A bounded local TCP fixture. HTTP response sequences and all assertions are
/// expressed in Gleam; the FFI contains only socket operations.
import gleam/bit_array
import gleam/erlang/process
import gleam/int
import gleam/list
import gleam/string
import tooling/system

pub type Response {
  Response(status: Int, headers: List(#(String, String)), body: String)
}

pub type Socket

pub fn with_responses(
  responses: List(Response),
  run: fn(String) -> Nil,
) -> List(String) {
  let assert Ok(#(listener, port)) = listen()
  let requests = process.new_subject()
  let worker =
    process.spawn_unlinked(fn() { serve(listener, responses, requests) })
  system.protect(
    fn() {
      run("http://127.0.0.1:" <> int.to_string(port))
      list.map(responses, fn(_) {
        let assert Ok(request) = process.receive(requests, 2000)
        request
      })
    },
    fn() {
      close(listener)
      process.kill(worker)
    },
  )
}

fn serve(
  listener: Socket,
  responses: List(Response),
  requests: process.Subject(String),
) -> Nil {
  case responses {
    [] -> Nil
    [response, ..rest] -> {
      let assert Ok(socket) = accept(listener)
      system.protect(
        fn() {
          let request = receive_headers(socket, "")
          process.send(requests, request)
          let headers =
            list.map(response.headers, fn(header) {
              header.0 <> ": " <> header.1 <> "\r\n"
            })
            |> string.join("")
          let data =
            "HTTP/1.1 "
            <> int.to_string(response.status)
            <> " Test\r\n"
            <> headers
            <> "Content-Length: "
            <> int.to_string(
              bit_array.byte_size(bit_array.from_string(response.body)),
            )
            <> "\r\nContent-Type: application/json\r\nConnection: close\r\n\r\n"
            <> response.body
          let assert Ok(_) = send_bytes(socket, bit_array.from_string(data))
          Nil
        },
        fn() { close(socket) },
      )
      serve(listener, rest, requests)
    }
  }
}

fn receive_headers(socket: Socket, accumulated: String) -> String {
  let assert True = string.byte_size(accumulated) < 65_536
  case string.contains(accumulated, "\r\n\r\n") {
    True -> accumulated
    False -> {
      let assert Ok(bytes) = receive_bytes(socket)
      let assert Ok(more) = bit_array.to_string(bytes)
      receive_headers(socket, accumulated <> more)
    }
  }
}

@external(erlang, "http_fixture_ffi", "listen")
fn listen() -> Result(#(Socket, Int), Nil)

@external(erlang, "http_fixture_ffi", "accept")
fn accept(listener: Socket) -> Result(Socket, Nil)

@external(erlang, "http_fixture_ffi", "receive_bytes")
fn receive_bytes(socket: Socket) -> Result(BitArray, Nil)

@external(erlang, "http_fixture_ffi", "send_bytes")
fn send_bytes(socket: Socket, bytes: BitArray) -> Result(Nil, Nil)

@external(erlang, "http_fixture_ffi", "close")
fn close(socket: Socket) -> Nil
