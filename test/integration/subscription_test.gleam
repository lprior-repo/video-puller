/// Integration tests for the subscription system
///
/// Covers the retained flow: the manager actor lifecycle, config persistence,
/// library records derived from engine output, and the direct-download job
/// queue.
import core/subscription_manager
import domain/core_types
import domain/subscription_types.{SubscriptionConfig}
import engine/ytdl_sub
import gleam/erlang/process
import gleam/list
import gleam/option.{type Option, None, Some}
import gleeunit
import gleeunit/should
import infra/db
import infra/migrator
import infra/repo
import infra/subscription_repo
import simplifile

pub fn main() {
  gleeunit.main()
}

// =============================================================================
// Test Helpers
// =============================================================================

fn setup_test_db(test_name: String) -> db.Db {
  let test_db = "/tmp/test_subscription_" <> test_name <> ".db"
  let _ = simplifile.delete(test_db)

  let conn = case db.init_db(test_db) {
    Ok(c) -> c
    Error(_) -> panic as "Failed to init test database"
  }

  case migrator.run_migrations(conn) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to run migrations"
  }

  conn
}

fn cleanup_test_db(conn: db.Db, test_name: String) {
  let _ = db.close(conn)
  let test_db = "/tmp/test_subscription_" <> test_name <> ".db"
  let _ = simplifile.delete(test_db)
}

fn test_video(
  id: String,
  title: String,
  duration: Option(Int),
) -> subscription_types.DiscoveredVideo {
  subscription_types.DiscoveredVideo(
    video_id: id,
    channel_id: None,
    channel_name: Some("Test Channel"),
    title: title,
    url: "file:///library/Test Channel/" <> id <> ".mp4",
    published_at: None,
    duration_seconds: duration,
    thumbnail_url: None,
  )
}

pub fn expiration_cleans_pending_rows_preserving_saved_boundary_unknown_and_pinned_test() {
  let conn = setup_test_db("expiration")
  let fixtures = [
    #("old", "Keep", Some(100), False),
    #("saved", "Keep", Some(100), True),
    #("boundary", "Keep", Some(200), False),
    #("unknown", "Keep", None, False),
    #("pinned", "Pinned", Some(100), False),
  ]
  list.each(fixtures, fn(fixture) {
    let #(id, channel, date, downloaded) = fixture
    let video =
      subscription_types.DiscoveredVideo(
        ..test_video(id, id, None),
        channel_name: Some(channel),
        published_at: date,
      )
    subscription_repo.mark_seen(conn, video, downloaded, None, None, 1)
    |> should.be_ok()
  })
  subscription_repo.remove_expired_pending_videos(conn, ["Keep"], 200)
  |> should.be_ok()
  subscription_repo.get_seen_video(conn, "old") |> should.equal(Ok(None))
  list.each(["saved", "boundary", "unknown", "pinned"], fn(id) {
    subscription_repo.is_seen(conn, id) |> should.equal(Ok(True))
  })
  subscription_repo.remove_expired_pending_videos(conn, ["Keep"], 200)
  |> should.be_ok()
  subscription_repo.remove_expired_pending_videos(conn, [], 200)
  |> should.be_ok()
  cleanup_test_db(conn, "expiration")
}

pub fn cleanup_replays_database_reconciliation_after_file_deletion_test() {
  let conn = setup_test_db("cleanup_replay")
  list.each([#("live", True), #("removed", True), #("pending", False)], fn(row) {
    subscription_repo.mark_seen(
      conn,
      test_video(row.0, row.0, None),
      row.1,
      None,
      None,
      1,
    )
    |> should.be_ok()
  })
  subscription_repo.remove_missing_downloads(conn, ["live"]) |> should.be_ok()
  subscription_repo.get_seen_video(conn, "removed") |> should.equal(Ok(None))
  subscription_repo.is_seen(conn, "live") |> should.equal(Ok(True))
  subscription_repo.is_seen(conn, "pending") |> should.equal(Ok(True))
  subscription_repo.remove_missing_downloads(conn, ["live"]) |> should.be_ok()
  subscription_repo.remove_missing_downloads(conn, []) |> should.be_ok()
  subscription_repo.is_seen(conn, "live") |> should.equal(Ok(False))
  subscription_repo.is_seen(conn, "pending") |> should.equal(Ok(True))
  cleanup_test_db(conn, "cleanup_replay")
}

/// Reconciliation enriches old rows without moving them to the top of history.
pub fn reconcile_refreshes_metadata_preserving_history_test() {
  let conn = setup_test_db("metadata_refresh")
  let library = "/tmp/test_subscription_metadata_refresh_library"
  let folder = library <> "/Test Channel/Season 2026"
  let _ = simplifile.create_directory_all(folder)
  let path = folder <> "/s2026.e100101 - Filename title.mp4"
  let sidecar = folder <> "/s2026.e100101 - Filename title.info.json"
  let _ = simplifile.write(path, "fixture")
  let _ =
    simplifile.write(
      sidecar,
      "{\"id\":\"metadata-test\",\"title\":\"Original video title\","
        <> "\"duration\":123,\"webpage_url\":\"https://www.youtube.com/watch?v=metadata-test\"}",
    )
  subscription_repo.mark_seen(
    conn,
    test_video("metadata-test", "Old title", None),
    True,
    None,
    Some("original-job"),
    100,
  )
  |> should.be_ok()
  subscription_manager.reconcile_library(conn, library, 200)
  |> should.equal(#(0, 0))
  let assert Ok(Some(video)) =
    subscription_repo.get_seen_video(conn, "metadata-test")
  video.title |> should.equal("Original video title")
  video.duration_seconds |> should.equal(Some(123))
  video.first_seen_at |> should.equal(100)
  video.job_id |> should.equal(Some("original-job"))
  let _ = simplifile.delete(path)
  let _ = simplifile.delete(sidecar)
  cleanup_test_db(conn, "metadata_refresh")
}

/// Get current Unix timestamp in seconds
fn get_timestamp() -> Int {
  get_system_time(Second)
}

type TimeUnit {
  Second
}

@external(erlang, "erlang", "system_time")
fn get_system_time(unit: TimeUnit) -> Int

// =============================================================================
// Subscription Manager Tests
// =============================================================================

/// Test that the subscription manager starts and reports status
pub fn subscription_manager_start_test() {
  let conn = setup_test_db("manager_start")

  case subscription_manager.start(conn) {
    Ok(subject) -> {
      let reply = process.new_subject()
      process.send(subject, subscription_manager.GetStatus(reply))

      case process.receive(reply, 1000) {
        Ok(status) -> {
          // Default config has subscriptions disabled
          status.enabled |> should.be_false()
          status.is_polling |> should.be_false()
        }
        Error(_) -> should.fail()
      }

      process.send(subject, subscription_manager.Shutdown)
      process.sleep(50)
    }
    Error(_) -> should.fail()
  }

  cleanup_test_db(conn, "manager_start")
}

/// Test that config updates are propagated to the manager and persisted
pub fn subscription_manager_config_update_test() {
  let conn = setup_test_db("manager_config")

  case subscription_manager.start(conn) {
    Ok(subject) -> {
      let new_config =
        SubscriptionConfig(
          enabled: True,
          poll_interval_minutes: 360,
          last_poll_at: None,
        )

      process.send(subject, subscription_manager.UpdateConfig(new_config))
      process.sleep(100)

      let reply = process.new_subject()
      process.send(subject, subscription_manager.GetStatus(reply))

      case process.receive(reply, 1000) {
        Ok(status) -> status.enabled |> should.be_true()
        Error(_) -> should.fail()
      }

      case subscription_repo.get_config(conn) {
        Ok(persisted) -> persisted.enabled |> should.be_true()
        Error(_) -> should.fail()
      }

      process.send(subject, subscription_manager.Shutdown)
      process.sleep(50)
    }
    Error(_) -> should.fail()
  }

  cleanup_test_db(conn, "manager_config")
}

/// Test config persistence roundtrip
pub fn config_persistence_test() {
  let conn = setup_test_db("config_persist")
  let timestamp = get_timestamp()

  let config =
    SubscriptionConfig(
      enabled: True,
      poll_interval_minutes: 720,
      last_poll_at: Some(timestamp - 3600),
    )

  case subscription_repo.update_config(conn, config, timestamp) {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case subscription_repo.get_config(conn) {
    Ok(loaded) -> {
      loaded.enabled |> should.be_true()
      loaded.poll_interval_minutes |> should.equal(720)
      loaded.last_poll_at |> should.equal(Some(timestamp - 3600))
    }
    Error(_) -> should.fail()
  }

  cleanup_test_db(conn, "config_persist")
}

// =============================================================================
// Seen Video Tracking Tests
// =============================================================================

/// Test download record tracking
pub fn seen_video_tracking_test() {
  let conn = setup_test_db("seen_tracking")

  let video = test_video("track1", "Test Video", Some(600))
  let timestamp = get_timestamp()

  case
    subscription_repo.mark_seen(
      conn,
      video,
      True,
      None,
      Some("job-123"),
      timestamp,
    )
  {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case subscription_repo.is_seen(conn, "track1") {
    Ok(True) -> Nil
    _ -> should.fail()
  }

  case subscription_repo.get_seen_video(conn, "track1") {
    Ok(Some(seen)) -> {
      seen.video_id |> should.equal("track1")
      seen.downloaded |> should.be_true()
      seen.job_id |> should.equal(Some("job-123"))
    }
    _ -> should.fail()
  }

  cleanup_test_db(conn, "seen_tracking")
}

/// Test that re-recording the same video does not duplicate rows
pub fn mark_seen_idempotency_test() {
  let conn = setup_test_db("seen_idempotent")

  let video = test_video("idem1", "Repeat Video", Some(600))
  let timestamp = get_timestamp()

  case subscription_repo.mark_seen(conn, video, True, None, None, timestamp) {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case
    subscription_repo.mark_seen(conn, video, True, None, None, timestamp + 60)
  {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case subscription_repo.count_seen_videos(conn) {
    Ok(count) -> count |> should.equal(1)
    Error(_) -> should.fail()
  }

  cleanup_test_db(conn, "seen_idempotent")
}

/// Channel cleanup retains desired feeds and deletes removed-channel rows;
/// an empty desired list is guarded against destructive cleanup.
pub fn remove_inactive_channels_preserves_desired_and_refuses_empty_test() {
  let conn = setup_test_db("remove_inactive_channels")
  let keep =
    subscription_types.DiscoveredVideo(
      video_id: "keep-video",
      channel_id: None,
      channel_name: Some("Keep Channel"),
      title: "Keep video",
      url: "https://example.com/keep-video",
      published_at: None,
      duration_seconds: None,
      thumbnail_url: None,
    )
  let remove =
    subscription_types.DiscoveredVideo(
      video_id: "remove-video",
      channel_id: None,
      channel_name: Some("Removed Channel"),
      title: "Removed video",
      url: "https://example.com/remove-video",
      published_at: None,
      duration_seconds: None,
      thumbnail_url: None,
    )
  subscription_repo.mark_seen(conn, keep, True, None, None, 100)
  |> should.be_ok()
  subscription_repo.mark_seen(conn, remove, True, None, None, 101)
  |> should.be_ok()

  subscription_repo.remove_inactive_channels(conn, ["Keep Channel"])
  |> should.be_ok()
  subscription_repo.get_seen_video(conn, "keep-video")
  |> should.be_ok()
  |> should.be_some()
  subscription_repo.get_seen_video(conn, "remove-video")
  |> should.be_ok()
  |> should.be_none()

  subscription_repo.remove_inactive_channels(conn, [])
  |> should.be_error()
  subscription_repo.count_seen_videos(conn)
  |> should.be_ok()
  |> should.equal(1)
  subscription_repo.get_seen_video(conn, "keep-video")
  |> should.be_ok()
  |> should.be_some()

  cleanup_test_db(conn, "remove_inactive_channels")
}

// =============================================================================
// Engine Output Mapping Tests
// =============================================================================

/// Test that engine library files map to library records
pub fn engine_added_files_recorded_test() {
  let conn = setup_test_db("engine_records")
  let library_dir = "/tmp/test_subscription_library"

  let _ = simplifile.create_directory_all(library_dir <> "/Chan A")
  let _ = simplifile.create_directory_all(library_dir <> "/Chan B")

  let video_one = library_dir <> "/Chan A/s2026.e091101 - Video One.mp4"
  let sidecar_one = library_dir <> "/Chan A/s2026.e091101 - Video One.info.json"
  let video_two = library_dir <> "/Chan B/Video Two.mkv"
  let thumb_two = library_dir <> "/Chan B/Video Two.jpg"

  let _ = simplifile.write(video_one, "video")
  let _ = simplifile.write(sidecar_one, "{}")
  let _ = simplifile.write(video_two, "video")
  let _ = simplifile.write(thumb_two, "image")

  // Only the media files are reported as downloads
  let added_files = [video_one, video_two]
  let timestamp = get_timestamp()

  list.each(added_files, fn(path) {
    let video = ytdl_sub.to_discovered_video(library_dir, path)
    let _ =
      subscription_repo.mark_seen(conn, video, True, None, None, timestamp)
    Nil
  })

  case subscription_repo.count_downloaded(conn) {
    Ok(count) -> count |> should.equal(2)
    Error(_) -> should.fail()
  }

  case
    subscription_repo.get_seen_video(
      conn,
      "Chan A/s2026.e091101 - Video One.mp4",
    )
  {
    Ok(Some(seen)) -> {
      seen.channel_name |> should.equal(Some("Chan A"))
      seen.title |> should.equal("Video One")
      // 2026-09-11 as a Unix timestamp
      seen.published_at |> should.equal(Some(1_789_084_800))
    }
    _ -> should.fail()
  }

  case subscription_repo.get_seen_video(conn, "Chan B/Video Two.mkv") {
    Ok(Some(seen)) -> {
      seen.title |> should.equal("Video Two")
      seen.duration_seconds |> should.equal(None)
    }
    _ -> should.fail()
  }

  // Re-recording the same files leaves the library size unchanged
  list.each(added_files, fn(path) {
    let video = ytdl_sub.to_discovered_video(library_dir, path)
    let _ =
      subscription_repo.mark_seen(conn, video, True, None, None, timestamp + 60)
    Nil
  })

  case subscription_repo.list_seen_videos(conn, 50, 0) {
    Ok(seen) -> list.length(seen) |> should.equal(2)
    Error(_) -> should.fail()
  }

  let _ = simplifile.delete(video_one)
  let _ = simplifile.delete(sidecar_one)
  let _ = simplifile.delete(video_two)
  let _ = simplifile.delete(thumb_two)
  let _ = simplifile.delete(library_dir <> "/Chan A")
  let _ = simplifile.delete(library_dir <> "/Chan B")
  let _ = simplifile.delete(library_dir)

  cleanup_test_db(conn, "engine_records")
}

// =============================================================================
// Direct Download Job Queue Tests
// =============================================================================

/// Test that a manual download job can reference a library record
pub fn job_from_subscription_test() {
  let conn = setup_test_db("job_create")

  let video = test_video("job1", "Tutorial on BEAM", Some(1200))
  let timestamp = get_timestamp()

  let job_id = "sub-job-" <> video.video_id

  case
    repo.insert_job(conn, core_types.new_job_id(job_id), video.url, timestamp)
  {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case
    subscription_repo.mark_seen(
      conn,
      video,
      True,
      None,
      Some(job_id),
      timestamp,
    )
  {
    Ok(_) -> Nil
    Error(_) -> should.fail()
  }

  case repo.get_job(conn, core_types.new_job_id(job_id)) {
    Ok(Some(job)) -> job.url |> should.equal(video.url)
    _ -> should.fail()
  }

  cleanup_test_db(conn, "job_create")
}

// =============================================================================
// Library Reconciliation Tests
// =============================================================================

/// A poll cut short before the engine printed its file report leaves files in
/// the library that the download archive skips on every later poll;
/// reconciliation records them, exactly once.
pub fn reconcile_library_records_unreported_files_test() {
  let conn = setup_test_db("reconcile")
  let library_dir = "/tmp/test_subscription_reconcile"
  let _ = simplifile.delete_all([library_dir])

  let season = library_dir <> "/Fireship/Season 2021"
  let episode = season <> "/s2021.e032001 - Short One.mp4"
  let _ = simplifile.create_directory_all(season)
  let _ = simplifile.write(episode, "video")
  let _ =
    simplifile.write(season <> "/s2021.e032001 - Short One-thumb.jpg", "image")
  let _ =
    simplifile.write(season <> "/s2021.e032001 - Short One.info.json", "{}")

  // Thumbnails and sidecars are not records
  subscription_manager.reconcile_library(conn, library_dir, 1000)
  |> should.equal(#(1, 0))

  subscription_repo.count_downloaded(conn)
  |> should.be_ok()
  |> should.equal(1)

  case subscription_repo.list_seen_videos(conn, 10, 0) {
    Ok([seen]) -> {
      seen.channel_name |> should.equal(Some("Fireship"))
      seen.title |> should.equal("Short One")
      seen.downloaded |> should.equal(True)
    }
    _ -> should.fail()
  }

  // A later pass finds the row and records nothing
  subscription_manager.reconcile_library(conn, library_dir, 2000)
  |> should.equal(#(0, 0))

  subscription_repo.count_downloaded(conn)
  |> should.be_ok()
  |> should.equal(1)

  let _ = simplifile.delete_all([library_dir])
  cleanup_test_db(conn, "reconcile")
}

// =============================================================================
// Poll phases
// =============================================================================

/// The two passes share one poll budget: the recent pass is capped by its own
/// setting, and the backfill keeps the rest - at least a minute of it
pub fn phase_timeouts_split_the_poll_budget_test() {
  // 360 minute poll, 30 minute recent budget
  subscription_manager.phase_timeouts(21_600_000, 1_800_000, True)
  |> should.equal(#(1_800_000, 19_800_000))

  // A short poll caps the recent pass at a quarter of the budget
  subscription_manager.phase_timeouts(90_000, 1_800_000, True)
  |> should.equal(#(22_500, 67_500))

  // Even a tiny budget leaves both passes time to run
  let #(recent, backfill) =
    subscription_manager.phase_timeouts(8000, 1_800_000, True)
  recent |> should.equal(1000)
  backfill |> should.equal(7000)
}
