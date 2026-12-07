import envoy
import gleam/list
import gleam/option.{None, Some}
import gleam/string
import gleeunit/should
import infra/http_fixture.{type Response, Response}
import infra/jellyfin
import simplifile
import tooling/system

pub fn request_uses_header_auth_and_does_not_follow_redirects_test() {
  let assert [request] =
    with_api(
      [Response(302, [#("Location", "http://127.0.0.1:1/leak")], "")],
      fn(base) {
        request(base, "fixture-token", "GET", "/Items?ParentId=library")
        |> should.be_error()
        Nil
      },
    )
  let assert [first_line, ..] = string.split(request, "\r\n")
  string.contains(first_line, "fixture-token") |> should.be_false()
  string.contains(string.lowercase(request), "x-emby-token: fixture-token")
  |> should.be_true()
}

pub fn watched_deletion_is_opt_in_and_excludes_active_and_resuming_items_test() {
  let requests =
    with_api(inventory_responses(sessions()), fn(_) {
      jellyfin.watched_video_paths_result() |> should.equal(Ok(None))
      envoy.set("JELLYFIN_DELETE_WATCHED", "true")
      jellyfin.watched_video_paths_result()
      |> should.equal(Ok(Some(["D:/Media/Done.mp4"])))
    })
  let assert [_, items, session] = requests
  string.contains(items, "ParentId=library") |> should.be_true()
  string.contains(items, "UserId=user") |> should.be_true()
  string.contains(session, "GET /Sessions ") |> should.be_true()
}

pub fn pressure_snapshot_protects_partial_rewatches_and_active_sessions_test() {
  let _ =
    with_api(inventory_responses(sessions()), fn(_) {
      jellyfin.cleanup_protected_paths_result()
      |> should.equal(Ok(Some(["D:/Media/Resume.mp4", "D:/Media/Active.mp4"])))
    })
  Nil
}

pub fn malformed_session_snapshot_never_returns_watched_candidates_test() {
  let _ =
    with_api(inventory_responses("{}"), fn(_) {
      envoy.set("JELLYFIN_DELETE_WATCHED", "true")
      jellyfin.watched_video_paths_result() |> should.be_error()
      Nil
    })
  Nil
}

pub fn private_key_file_is_read_locally_and_refresh_is_library_scoped_test() {
  let assert Ok(root) = system.temp_directory("jellyfin-token-")
  let token_path = root <> "/token"
  let assert Ok(_) = simplifile.write(token_path, "fixture-file-token\n")
  system.protect(
    fn() {
      let assert [request] =
        with_api([Response(204, [], "")], fn(_) {
          envoy.unset("JELLYFIN_API_KEY")
          envoy.set("JELLYFIN_API_KEY_FILE", token_path)
          jellyfin.refresh_library_result(30_000) |> should.equal(Ok(Nil))
          jellyfin.refresh_library_result(30_000) |> should.equal(Ok(Nil))
        })
      string.contains(request, "POST /Items/library/Refresh?")
      |> should.be_true()
      string.contains(request, "/Library/Refresh") |> should.be_false()
      string.contains(
        string.lowercase(request),
        "x-emby-token: fixture-file-token",
      )
      |> should.be_true()
    },
    fn() {
      let _ = system.remove_tree(root)
      Nil
    },
  )
}

pub fn missing_credential_file_blocks_cleanup_test() {
  let _ =
    with_api([], fn(_) {
      envoy.unset("JELLYFIN_API_KEY")
      envoy.set("JELLYFIN_API_KEY_FILE", "missing-jellyfin-test-credential")
      envoy.set("JELLYFIN_DELETE_WATCHED", "true")
      jellyfin.watched_video_paths_result() |> should.be_error()
      jellyfin.cleanup_protected_paths_result() |> should.be_error()
      Nil
    })
  Nil
}

pub fn wrong_library_root_never_returns_a_cleanup_snapshot_test() {
  let _ =
    with_api(
      [
        Response(
          200,
          [],
          "[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:/Other\"]}]",
        ),
      ],
      fn(_) {
        jellyfin.cleanup_protected_paths_result() |> should.be_error()
        Nil
      },
    )
  Nil
}

fn inventory_responses(sessions: String) -> List(Response) {
  [
    Response(
      200,
      [],
      "[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:/Media\"]}]",
    ),
    Response(
      200,
      [],
      "{\"Items\":["
        <> "{\"Id\":\"done\",\"Name\":\"Done\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Done.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":0}},"
        <> "{\"Id\":\"resume\",\"Name\":\"Resume\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Resume.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":100}},"
        <> "{\"Id\":\"active\",\"Name\":\"Active\",\"Type\":\"Episode\",\"Path\":\"D:/Media/Active.mp4\",\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":0}}"
        <> "],\"TotalRecordCount\":3,\"StartIndex\":0}",
    ),
    Response(200, [], sessions),
  ]
}

fn sessions() -> String {
  "[{\"NowPlayingItem\":{\"Id\":\"active\"}}]"
}

fn with_api(responses: List(Response), run: fn(String) -> Nil) -> List(String) {
  let names = [
    "JELLYFIN_URL",
    "JELLYFIN_API_KEY",
    "JELLYFIN_API_KEY_FILE",
    "JELLYFIN_LIBRARY_ID",
    "JELLYFIN_USER_ID",
    "JELLYFIN_DELETE_WATCHED",
    "LIBRARY_DIR",
  ]
  let saved = list.map(names, fn(name) { #(name, envoy.get(name)) })
  system.protect(
    fn() {
      http_fixture.with_responses(responses, fn(base) {
        envoy.set("JELLYFIN_URL", base)
        envoy.set("JELLYFIN_API_KEY", "fixture-token")
        envoy.unset("JELLYFIN_API_KEY_FILE")
        envoy.set("JELLYFIN_LIBRARY_ID", "library")
        envoy.set("JELLYFIN_USER_ID", "user")
        envoy.unset("JELLYFIN_DELETE_WATCHED")
        envoy.set("LIBRARY_DIR", "D:/Media")
        system.protect(fn() { run(base) }, fn() {
          let _ = clear_refresh(#(JellyfinFfi, Refresh, base, "library"))
          Nil
        })
      })
    },
    fn() {
      list.each(saved, fn(pair) {
        case pair.1 {
          Ok(value) -> envoy.set(pair.0, value)
          Error(_) -> envoy.unset(pair.0)
        }
      })
    },
  )
}

type CacheModule {
  JellyfinFfi
}

type CacheKind {
  Refresh
}

@external(erlang, "persistent_term", "erase")
fn clear_refresh(key: #(CacheModule, CacheKind, String, String)) -> Bool

@external(erlang, "jellyfin_ffi", "request")
fn request(
  base: String,
  token: String,
  method: String,
  path: String,
) -> Result(String, String)
