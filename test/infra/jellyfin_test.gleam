import domain/media_server
import engine/ytdl_sub
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None, Some}
import gleam/string
import gleeunit/should
import infra/jellyfin.{ActiveItem, Item}

pub fn target_defaults_preserve_plex_and_reject_typos_test() {
  media_server.parse(None) |> should.equal(Ok(media_server.Plex))
  media_server.parse(Some(" Jellyfin "))
  |> should.equal(Ok(media_server.Jellyfin))
  media_server.parse(Some("jellyfn")) |> should.be_error()
}

pub fn jellyfin_manifest_keeps_existing_channel_archive_identity_test() {
  let layout = ytdl_sub.layout("/tmp/jellyfin-manifest")
  let channels = [
    ytdl_sub.Channel(
      Some("Existing Channel"),
      "https://www.youtube.com/@existing",
    ),
  ]
  let output =
    ytdl_sub.subscriptions_content(layout, channels, [], media_server.Jellyfin)
  output |> string.contains("Jellyfin TV Show by Date:\n") |> should.be_true()
  output |> string.contains("Plex TV Show by Date:") |> should.be_false()
  output
  |> string.contains(
    "\"Existing Channel\": \"https://www.youtube.com/@existing\"",
  )
  |> should.be_true()
  output
  |> string.contains("tv_show_directory: \"/tmp/jellyfin-manifest/library\"")
  |> should.be_true()
}

pub fn windows_transaction_output_normalizes_drive_and_unc_paths_test() {
  let output =
    "Files created:\r\n----------------------------------------\r\nD:\\Media\\YouTube\\Channel\\Season 2026\r\n  s2026.e010100 - One.mp4\r\n    Video Tags:\r\n      arbitrary text\r\n\\\\nas\\videos\\Channel\\Season 2026\r\n  s2026.e010200 - Two.mkv\r\nFiles removed:\r\nD:\\Media\\YouTube\r\n  old.mp4\r\n"
  let parsed = ytdl_sub.parse_pull_output(output)
  parsed.added_files
  |> should.equal([
    "D:/Media/YouTube/Channel/Season 2026/s2026.e010100 - One.mp4",
    "//nas/videos/Channel/Season 2026/s2026.e010200 - Two.mkv",
  ])
  parsed.downloaded |> should.equal(2)
}

pub fn windows_discovered_video_keeps_channel_and_identity_test() {
  let video =
    ytdl_sub.to_discovered_video(
      "D:/Media/library",
      "D:\\Media\\library\\Channel\\Season 2026\\s2026.e010100 - Title.mp4",
    )
  video.channel_name |> should.equal(Some("Channel"))
  video.title |> should.equal("Title")
}

pub fn file_only_mode_is_distinct_from_partial_api_configuration_test() {
  jellyfin.parse_config("http://localhost:8096", "", "", "")
  |> should.equal(Ok(None))
  jellyfin.parse_config("", "secret", "", "user") |> should.be_error()
  jellyfin.parse_config("", "", "library", "user") |> should.be_error()
  let config =
    jellyfin.parse_config("", "secret", "library", "user") |> should.be_ok()
  config
  |> should.equal(
    Some(jellyfin.Config("http://127.0.0.1:8096", "secret", "library", "user")),
  )
}

pub fn unsafe_jellyfin_configuration_is_rejected_test() {
  jellyfin.parse_config("file:///etc", "secret", "library", "user")
  |> should.be_error()
  jellyfin.parse_config(
    "http://user:password@localhost",
    "secret",
    "library",
    "user",
  )
  |> should.be_error()
  jellyfin.parse_config(
    "http://localhost?secret=bad",
    "secret",
    "library",
    "user",
  )
  |> should.be_error()
  jellyfin.parse_config(
    "http://localhost",
    "secret\r\nInjected: true",
    "library",
    "user",
  )
  |> should.be_error()
  jellyfin.parse_config("http://localhost", "secret", "../library", "user")
  |> should.be_error()
}

pub fn file_only_web_link_does_not_require_or_include_a_token_test() {
  jellyfin.web_url("")
  |> should.equal(Some("http://127.0.0.1:8096/web/index.html"))
  jellyfin.web_url("https://media.example/jellyfin/")
  |> should.equal(Some("https://media.example/jellyfin/web/index.html"))
  jellyfin.web_url("javascript:alert(1)") |> should.equal(None)
}

pub fn complete_episode_metadata_preserves_windows_paths_test() {
  let page =
    jellyfin.parse_page_json(page_json(
      [episode("a", "D:\\Media\\One.mp4", True, 0)],
      1,
      0,
    ))
    |> should.be_ok()
  page.items
  |> should.equal([Item("a", "Video a", ["D:/Media/One.mp4"], True, 0)])
}

pub fn missing_or_invalid_playback_data_blocks_cleanup_test() {
  let valid = json.to_string(episode("a", "/media/one.mp4", True, 0))
  let missing =
    string.replace(
      valid,
      "\"UserData\":{\"Played\":true,\"PlaybackPositionTicks\":0}",
      "\"UserData\":{}",
    )
  jellyfin.parse_page_json(
    "{\"Items\":[" <> missing <> "],\"TotalRecordCount\":1,\"StartIndex\":0}",
  )
  |> should.be_error()
  jellyfin.parse_page_json(page_json(
    [episode("a", "/media/one.mp4", True, -1)],
    1,
    0,
  ))
  |> should.be_error()
  jellyfin.parse_page_json("{}") |> should.be_error()
  jellyfin.parse_page_json("<html>unavailable</html>") |> should.be_error()
}

pub fn paginated_inventory_requires_all_pages_and_consistent_totals_test() {
  let first =
    list.range(1, 500)
    |> list.map(fn(index) {
      episode(
        int.to_string(index),
        "/media/" <> int.to_string(index) <> ".mp4",
        False,
        0,
      )
    })
  let second = [episode("501", "/media/501.mp4", True, 0)]
  let items =
    jellyfin.collect_items(fn(start) {
      case start {
        0 -> Ok(page_json(first, 501, 0))
        500 -> Ok(page_json(second, 501, 500))
        _ -> Error("unexpected request")
      }
    })
    |> should.be_ok()
  list.length(items) |> should.equal(501)
  jellyfin.collect_items(fn(start) {
    case start {
      0 -> Ok(page_json(first, 501, 0))
      _ -> Ok(page_json(second, 502, 500))
    }
  })
  |> should.be_error()
}

pub fn truncated_or_duplicate_inventory_is_not_a_cleanup_snapshot_test() {
  jellyfin.collect_items(fn(_) {
    Ok(page_json([episode("a", "/media/a.mp4", True, 0)], 2, 0))
  })
  |> should.be_error()
  jellyfin.collect_items(fn(_) {
    Ok(page_json(
      [
        episode("a", "/media/a.mp4", True, 0),
        episode("a", "/media/a.mp4", True, 0),
      ],
      2,
      0,
    ))
  })
  |> should.be_error()
  jellyfin.collect_items(fn(_) { Ok(page_json([], 0, 1)) }) |> should.be_error()
  jellyfin.collect_items(fn(_) { Error("server down") })
  |> should.equal(Error("server down"))
}

pub fn active_sessions_and_rewatch_positions_are_protected_test() {
  let items = [
    Item("one", "One", ["D:/media/one.mp4"], True, 0),
    Item("two", "Two", ["D:/media/two.mp4", "D:/media/two-alt.mkv"], True, 10),
  ]
  jellyfin.protected_paths(items, [ActiveItem("one", [])])
  |> should.equal(
    Ok(["D:/media/two.mp4", "D:/media/two-alt.mkv", "D:/media/one.mp4"]),
  )
  jellyfin.protected_paths(items, [ActiveItem("unknown", [])])
  |> should.be_error()
  jellyfin.protected_paths(items, [ActiveItem("movie", ["D:/movies/other.mkv"])])
  |> should.be_error()
}

pub fn cleanup_requires_the_actual_dedicated_library_root_test() {
  let valid =
    "[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:\\\\Media\\\\YouTube\"]}]"
  jellyfin.validate_library_json(valid, "library", "D:/Media/YouTube")
  |> should.equal(Ok(Nil))
  jellyfin.validate_library_json(valid, "library", "D:/Other/YouTube")
  |> should.be_error()
  jellyfin.validate_library_json(valid, "missing", "D:/Media/YouTube")
  |> should.be_error()
  jellyfin.validate_library_json(
    "[{\"ItemId\":\"library\",\"CollectionType\":\"tvshows\",\"Locations\":[\"D:/Media/YouTube\",\"D:/Other\"]}]",
    "library",
    "D:/Media/YouTube",
  )
  |> should.be_error()
  jellyfin.validate_library_json(
    "[{\"ItemId\":\"library\",\"CollectionType\":\"movies\",\"Locations\":[\"D:/Media/YouTube\"]}]",
    "library",
    "D:/Media/YouTube",
  )
  |> should.be_error()
}

pub fn missing_active_item_identity_or_paths_are_fail_closed_test() {
  jellyfin.parse_sessions_json("[{\"NowPlayingItem\":{}}]") |> should.be_error()
  jellyfin.parse_sessions_json(
    "[{\"NowPlayingItem\":{\"Id\":\"a\",\"Path\":\"relative.mp4\"}}]",
  )
  |> should.be_error()
  jellyfin.parse_sessions_json("[{\"NowPlayingItem\":null},{}]")
  |> should.equal(Ok([]))
  jellyfin.parse_sessions_json("[{\"NowPlayingItem\":{\"Id\":\"a\"}}]")
  |> should.equal(Ok([ActiveItem("a", [])]))
  jellyfin.parse_sessions_json("{}") |> should.be_error()
}

fn episode(id: String, path: String, played: Bool, position: Int) -> json.Json {
  json.object([
    #("Id", json.string(id)),
    #("Name", json.string("Video " <> id)),
    #("Type", json.string("Episode")),
    #("Path", json.string(path)),
    #(
      "UserData",
      json.object([
        #("Played", json.bool(played)),
        #("PlaybackPositionTicks", json.int(position)),
      ]),
    ),
  ])
}

fn page_json(items: List(json.Json), total: Int, start: Int) -> String {
  json.object([
    #("Items", json.array(items, fn(item) { item })),
    #("TotalRecordCount", json.int(total)),
    #("StartIndex", json.int(start)),
  ])
  |> json.to_string
}
