import engine/download_history
import engine/playback_history
import envoy
import gleam/list
import gleam/string
import gleeunit
import gleeunit/should
import simplifile

pub fn main() {
  gleeunit.main()
}

pub fn durable_remember_is_idempotent_and_snapshot_is_private_test() {
  let root = "/tmp/test_download_history_durable"
  let _ = simplifile.delete_all([root])
  let id = "a1b2c3d4e5F"
  download_history.remember(root, id) |> should.be_ok
  download_history.remember(root, id) |> should.be_ok
  download_history.known_ids(root) |> should.be_ok |> should.equal([id])

  let snapshot = root <> "/ytdl-sub/jobs/private.txt"
  download_history.write_snapshot(root, snapshot) |> should.be_ok
  simplifile.read(snapshot)
  |> should.be_ok
  |> should.equal("youtube " <> id <> "\n")
  simplifile.write(snapshot, "youtube z9y8x7w6v5U\n") |> should.be_ok
  download_history.known_ids(root) |> should.be_ok |> should.equal([id])
}

pub fn refresh_imports_valid_completed_media_and_ytdl_sub_archives_test() {
  let root = "/tmp/test_download_history_refresh"
  let _ = simplifile.delete_all([root])
  let show = root <> "/library/Live Show/Season 2026"
  let retired = root <> "/retired-library/Old Show/Season 2025"
  simplifile.create_directory_all(show) |> should.be_ok
  simplifile.create_directory_all(retired) |> should.be_ok
  simplifile.create_directory_all(root <> "/cache/video-metadata")
  |> should.be_ok

  let media = show <> "/s2026.e1012 - Live.mp4"
  simplifile.write(media, "complete") |> should.be_ok
  simplifile.write(
    show <> "/s2026.e1012 - Live.info.json",
    "{\"id\":\"abcde12345Z\",\"title\":\"Live\"}",
  )
  |> should.be_ok
  simplifile.write(
    root <> "/library/Live Show/.ytdl-sub-Live-download-archive.json",
    "{\"zzzzz12345Z\":{\"upload_date\":\"2026-10-12\",\"extractor\":\"youtube\",\"file_names\":[\"x\"]}}",
  )
  |> should.be_ok
  simplifile.write(
    root <> "/retired-library/Old Show/.ytdl-sub-Old-download-archive.json",
    "{\"yyyyy12345Y\":{\"upload_date\":\"2025-10-12\",\"extractor\":\"YouTube\",\"file_names\":[]}}",
  )
  |> should.be_ok
  simplifile.write(
    root <> "/library/Live Show/.ytdl-sub-Other-download-archive.json",
    "{\"xxxxx12345X\":{\"extractor\":\"vimeo\",\"file_names\":[]}}",
  )
  |> should.be_ok

  download_history.refresh(root) |> should.be_ok
  download_history.known_ids(root)
  |> should.be_ok
  |> list.sort(by: string.compare)
  |> should.equal(["abcde12345Z", "yyyyy12345Y", "zzzzz12345Z"])
}

pub fn invalid_ids_are_rejected_test() {
  let root = "/tmp/test_download_history_bad"
  let _ = simplifile.delete_all([root])
  download_history.remember(root, "not-a-video-id") |> should.be_error
}

pub fn relocated_live_and_retired_archives_enter_private_ledger_test() {
  let root = "/tmp/test_download_history_relocated"
  let data = root <> "/private-state"
  let media = root <> "/media"
  let _ = simplifile.delete_all([root])
  let previous = envoy.get("LIBRARY_DIR")
  let _ = envoy.set("LIBRARY_DIR", media <> "/YouTube")
  simplifile.create_directory_all(media <> "/YouTube/Live") |> should.be_ok()
  simplifile.create_directory_all(media <> "/retired-library/Old")
  |> should.be_ok()
  simplifile.write(
    media <> "/YouTube/Live/.ytdl-sub-Live-download-archive.json",
    "{\"abcde12345Z\":{\"extractor\":\"youtube\"}}",
  )
  |> should.be_ok()
  simplifile.write(
    media <> "/retired-library/Old/.ytdl-sub-Old-download-archive.json",
    "{\"zzzzz12345Z\":{\"extractor\":\"youtube\"}}",
  )
  |> should.be_ok()
  let refreshed = download_history.refresh(data)
  case previous {
    Ok(value) -> envoy.set("LIBRARY_DIR", value)
    Error(_) -> envoy.unset("LIBRARY_DIR")
  }
  refreshed |> should.be_ok()
  download_history.known_ids(data)
  |> should.be_ok()
  |> list.sort(by: string.compare)
  |> should.equal(["abcde12345Z", "zzzzz12345Z"])
  let _ = simplifile.delete_all([root])
}

pub fn window_snapshot_retries_only_verified_missing_recent_media_test() {
  let root = "/tmp/test_download_history_window"
  let _ = simplifile.delete_all([root])
  let live = root <> "/library/Active Show"
  let retired = root <> "/retired-library/Retired Show"
  let season = "/Season 2026"
  simplifile.create_directory_all(live <> season) |> should.be_ok
  simplifile.create_directory_all(retired <> season) |> should.be_ok
  let present = "present0001"
  let recoverable = "missing0001"
  let old = "expired0001"
  let future = "future00001"
  let retired_id = "retired0001"
  let duplicate = "dupline0001"
  let unsafe = "outside0001"
  let symlink = "symlink0001"
  let legacy = "legacy00001"
  let known_only = "ledger00001"
  let played = "played00001"
  let archived_short = "shorts00001"
  let cut = 1_767_225_600
  let bounds = #(cut, cut + 30 * 86_400)
  let file = fn(name) { "Season 2026/" <> name <> ".mp4" }
  let date = "2026-01-01"

  write_map(live, [
    episode_mapping(present, date, file("present")),
    episode_mapping(recoverable, date, file("missing")),
    episode_mapping(played, date, file("fully watched and removed")),
    episode_mapping(archived_short, date, file("Removed clip [YouTube Short]")),
    episode_mapping(old, "2025-12-31", file("old")),
    episode_mapping(future, "2026-02-01", file("future")),
    episode_mapping(duplicate, date, file("missing duplicate")),
    episode_mapping(unsafe, date, "../outside.mp4"),
    episode_mapping(symlink, date, file("symlink")),
    "\"" <> legacy <> "\":{\"extractor\":\"youtube\"}",
  ])
  write_map(retired, [
    episode_mapping(retired_id, date, file("retired missing")),
    episode_mapping(duplicate, date, file("in retired")),
  ])
  simplifile.write(live <> "/" <> file("present"), "complete") |> should.be_ok
  simplifile.write(retired <> "/" <> file("in retired"), "complete")
  |> should.be_ok
  simplifile.create_symlink("missing-target", live <> "/" <> file("symlink"))
  |> should.be_ok
  download_history.remember(root, known_only) |> should.be_ok
  playback_history.record(root, played, cut) |> should.be_ok
  playback_history.record(root, played, cut + 10) |> should.be_ok
  playback_history.count_since(root, cut) |> should.equal(Ok(1))
  playback_history.count_since(root, cut + 1) |> should.equal(Ok(0))

  let snapshot = root <> "/window.txt"
  simplifile.write(snapshot <> ".backup", "youtube " <> recoverable <> "\n")
  |> should.be_ok
  download_history.write_window_snapshot(root, snapshot, bounds) |> should.be_ok
  simplifile.is_file(snapshot <> ".backup") |> should.be_ok |> should.be_false
  let written = simplifile.read(snapshot) |> should.be_ok
  string.contains(written, "youtube " <> recoverable <> "\n") |> should.be_false
  download_history.known_ids(root)
  |> should.be_ok
  |> list.contains(recoverable)
  |> should.be_true
  list.each(
    [
      present,
      old,
      future,
      retired_id,
      duplicate,
      unsafe,
      symlink,
      legacy,
      known_only,
      played,
      archived_short,
    ],
    fn(id) {
      string.contains(written, "youtube " <> id <> "\n") |> should.be_true
    },
  )

  simplifile.write(live <> "/" <> file("missing"), "recovered") |> should.be_ok
  download_history.write_window_snapshot(root, snapshot, bounds) |> should.be_ok
  simplifile.read(snapshot)
  |> should.be_ok
  |> string.contains("youtube " <> recoverable <> "\n")
  |> should.be_true
}

fn write_map(show: String, entries: List(String)) -> Nil {
  simplifile.write(
    show <> "/.ytdl-sub-Show-download-archive.json",
    "{" <> string.join(entries, ",") <> "}",
  )
  |> should.be_ok
  Nil
}

fn episode_mapping(id: String, date: String, path: String) -> String {
  "\""
  <> id
  <> "\":{\"extractor\":\"youtube\",\"upload_date\":\""
  <> date
  <> "\",\"file_names\":[\""
  <> path
  <> "\"]}"
}
