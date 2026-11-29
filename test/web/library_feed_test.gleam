import domain/subscription_types.{SeenVideo}
import engine/ytdl_sub
import envoy
import gleam/list
import gleam/option.{None, Some}
import gleeunit/should
import simplifile
import web/library_feed

pub fn cards_use_local_metadata_and_individual_plex_index_test() {
  let root = "/tmp/test_library_feed_cache"
  let _ = simplifile.delete_all([root])
  let folder = root <> "/library/Channel/Season 2026"
  let _ = simplifile.create_directory_all(folder)
  let _ = simplifile.create_directory_all(root <> "/cache")
  let path = folder <> "/video.mp4"
  let _ = simplifile.write(path, "fixture")
  let _ =
    simplifile.write(
      folder <> "/video.info.json",
      "{\"id\":\"abc123DEF_-\",\"description\":\"Original description\",\"view_count\":12345}",
    )
  let _ =
    simplifile.write(
      root <> "/cache/plex-index.json",
      "{\"" <> path <> "\":\"123\"}",
    )
  let previous_root = envoy.get("DATA_DIR")
  let previous_machine = envoy.get("PLEX_MACHINE_ID")
  envoy.set("DATA_DIR", root)
  envoy.set("PLEX_MACHINE_ID", "fixture-server")
  let video =
    SeenVideo(
      video_id: "abc123DEF_-",
      channel_id: None,
      channel_name: Some("Channel"),
      title: "Original title",
      url: "https://www.youtube.com/watch?v=abc123DEF_-",
      published_at: Some(100),
      duration_seconds: Some(120),
      thumbnail_url: None,
      first_seen_at: 200,
      downloaded: True,
      skipped: False,
      skip_reason: None,
      job_id: None,
    )
  let cards = library_feed.cards(ytdl_sub.layout(root), [video])
  let card = list.first(cards) |> should.be_ok()
  card.description |> should.equal(Some("Original description"))
  card.view_count |> should.equal(Some(12_345))
  card.plex_url
  |> should.equal(Some(
    "http://127.0.0.1:32400/web/index.html#!/server/fixture-server/details?key=%2Flibrary%2Fmetadata%2F123",
  ))
  case previous_root {
    Ok(value) -> envoy.set("DATA_DIR", value)
    Error(_) -> envoy.unset("DATA_DIR")
  }
  case previous_machine {
    Ok(value) -> envoy.set("PLEX_MACHINE_ID", value)
    Error(_) -> envoy.unset("PLEX_MACHINE_ID")
  }
  let _ = simplifile.delete_all([root])
  Nil
}

pub fn jellyfin_cards_ignore_legacy_plex_cache_and_keep_real_jellyfin_item_links_test() {
  let root = "/tmp/test_library_feed_jellyfin_cache"
  let _ = simplifile.delete_all([root])
  let folder = root <> "/library/Channel/Season 2026"
  simplifile.create_directory_all(folder) |> should.be_ok()
  simplifile.create_directory_all(root <> "/cache") |> should.be_ok()
  let path = folder <> "/video.mp4"
  simplifile.write(path, "fixture") |> should.be_ok()
  simplifile.write(folder <> "/video.info.json", "{\"id\":\"abc123DEF_-\"}")
  |> should.be_ok()
  simplifile.write(
    root <> "/cache/plex-index.json",
    "{\"" <> path <> "\":\"legacy-plex-id\"}",
  )
  |> should.be_ok()
  let names = [
    "DATA_DIR",
    "MEDIA_SERVER",
    "JELLYFIN_URL",
    "JELLYFIN_API_KEY",
    "JELLYFIN_API_KEY_FILE",
    "JELLYFIN_LIBRARY_ID",
    "JELLYFIN_USER_ID",
  ]
  let previous = list.map(names, fn(name) { #(name, envoy.get(name)) })
  envoy.set("DATA_DIR", root)
  envoy.set("MEDIA_SERVER", "jellyfin")
  envoy.set("JELLYFIN_URL", "http://127.0.0.1:8096")
  envoy.set("JELLYFIN_API_KEY", "fixture-only")
  envoy.unset("JELLYFIN_API_KEY_FILE")
  envoy.set("JELLYFIN_LIBRARY_ID", "library-fixture")
  envoy.set("JELLYFIN_USER_ID", "user-fixture")
  let video =
    SeenVideo(
      video_id: "abc123DEF_-",
      channel_id: None,
      channel_name: Some("Channel"),
      title: "Original title",
      url: "https://www.youtube.com/watch?v=abc123DEF_-",
      published_at: Some(100),
      duration_seconds: Some(120),
      thumbnail_url: None,
      first_seen_at: 200,
      downloaded: True,
      skipped: False,
      skip_reason: None,
      job_id: None,
    )
  let layout = ytdl_sub.layout(root)
  let fallback =
    library_feed.cards(layout, [video]) |> list.first |> should.be_ok()
  fallback.plex_url |> should.equal(None)
  simplifile.write(
    root <> "/cache/jellyfin-index.json",
    "{\"" <> path <> "\":\"jellyfin-item\"}",
  )
  |> should.be_ok()
  let mapped =
    library_feed.cards(layout, [video]) |> list.first |> should.be_ok()
  mapped.plex_url
  |> should.equal(Some(
    "http://127.0.0.1:8096/web/index.html#!/details?id=jellyfin-item",
  ))
  list.each(previous, fn(saved) {
    case saved.1 {
      Ok(value) -> envoy.set(saved.0, value)
      Error(_) -> envoy.unset(saved.0)
    }
  })
  let _ = simplifile.delete_all([root])
  Nil
}
