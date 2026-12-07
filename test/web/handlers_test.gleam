import core/subscription_manager
import domain/core_types
import domain/subscription_types.{
  DiscoveredVideo, SubscriptionConfig, SubscriptionStatus,
}
import engine/channel_import
import engine/subscription_progress.{Snapshot}
import engine/ytdl_sub
import engine/ytdlp
import envoy
import gleam/erlang/process
import gleam/http
import gleam/http/response
import gleam/list
import gleam/option.{None, Some}
import gleam/string
import gleeunit
import gleeunit/should
import infra/db
import infra/migrator
import infra/repo
import infra/subscription_repo
import lustre/element.{to_document_string}
import simplifile
import web/handlers
import web/middleware
import web/templates
import wisp/simulate

pub fn main() {
  gleeunit.main()
}

// =============================================================================
// Helper functions for testing
// =============================================================================

/// Create a test database and context for handler tests
fn setup_test_db(test_name: String) -> #(db.Db, middleware.Context) {
  let test_db = "/tmp/test_handlers_" <> test_name <> ".db"
  let _ = simplifile.delete(test_db)

  let conn = case db.init_db(test_db) {
    Ok(c) -> c
    Error(_) -> panic as "Failed to init test database"
  }

  case migrator.run_migrations(conn) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to run migrations"
  }

  let ctx =
    middleware.new_context(
      conn,
      "/tmp/static",
      "/tmp/test_downloads_" <> test_name,
    )

  #(conn, ctx)
}

/// Clean up test database
fn cleanup_test_db(conn: db.Db, test_name: String) {
  let _ = db.close(conn)
  let test_db = "/tmp/test_handlers_" <> test_name <> ".db"
  let _ = simplifile.delete(test_db)
}

// =============================================================================
// Test get_parent_directory function
// =============================================================================

pub fn get_parent_directory_simple_test() {
  handlers.get_parent_directory("/home/user/videos/file.mp4")
  |> should.equal("/home/user/videos")
}

pub fn get_parent_directory_root_test() {
  handlers.get_parent_directory("/file.mp4")
  |> should.equal("/")
}

pub fn get_parent_directory_nested_test() {
  handlers.get_parent_directory(
    "/home/user/downloads/videos/subfolder/video.mp4",
  )
  |> should.equal("/home/user/downloads/videos/subfolder")
}

pub fn get_parent_directory_no_extension_test() {
  handlers.get_parent_directory("/home/user/videos/myfile")
  |> should.equal("/home/user/videos")
}

pub fn get_parent_directory_empty_test() {
  handlers.get_parent_directory("")
  |> should.equal(".")
}

pub fn get_parent_directory_single_component_test() {
  handlers.get_parent_directory("file.mp4")
  |> should.equal(".")
}

pub fn get_parent_directory_trailing_slash_test() {
  handlers.get_parent_directory("/home/user/videos/")
  |> should.equal("/home/user/videos")
}

/// The settings page reflects the manager's configured output and installed yt-dlp.
pub fn settings_uses_effective_output_and_yt_dlp_version_test() {
  let #(conn, ctx) = setup_test_db("settings_effective_output")
  let response = handlers.settings(simulate.request(http.Get, "/settings"), ctx)
  let body = simulate.read_body(response)

  response.status |> should.equal(200)
  body |> string.contains(ctx.output_directory) |> should.be_true()
  body |> string.contains("yt-dlp Version") |> should.be_true()
  body |> string.contains("2024.11.18") |> should.be_false()

  cleanup_test_db(conn, "settings_effective_output")
}

pub fn get_parent_directory_multiple_extensions_test() {
  handlers.get_parent_directory("/home/user/videos/archive.tar.gz")
  |> should.equal("/home/user/videos")
}

pub fn plex_library_url_uses_native_media_route_when_machine_id_present_test() {
  handlers.plex_library_url_for(
    "http://127.0.0.1:32400/",
    Some("machine123"),
    Some("4"),
  )
  |> should.equal(Some(
    "http://127.0.0.1:32400/web/index.html#!/media/machine123/com.plexapp.plugins.library?source=4",
  ))
}

pub fn plex_library_url_falls_back_to_web_without_machine_id_test() {
  handlers.plex_library_url_for("http://127.0.0.1:32400", None, Some("4"))
  |> should.equal(Some("http://127.0.0.1:32400/web"))
}

// =============================================================================
// Test validate_video_url function
// =============================================================================

pub fn validate_video_url_https_test() {
  case handlers.validate_video_url("https://youtube.com/watch?v=123") {
    Ok(url) -> url |> should.equal("https://youtube.com/watch?v=123")
    Error(_) -> should.fail()
  }
}

pub fn validate_video_url_http_test() {
  case handlers.validate_video_url("http://example.com/video") {
    Ok(url) -> url |> should.equal("http://example.com/video")
    Error(_) -> should.fail()
  }
}

pub fn validate_video_url_no_protocol_test() {
  handlers.validate_video_url("youtube.com/watch?v=123")
  |> should.be_error()
}

pub fn validate_video_url_empty_test() {
  handlers.validate_video_url("")
  |> should.be_error()
}

pub fn validate_video_url_whitespace_test() {
  handlers.validate_video_url("   ")
  |> should.be_error()
}

pub fn validate_video_url_trim_whitespace_test() {
  case handlers.validate_video_url("  https://youtube.com/watch?v=123  ") {
    Ok(url) -> url |> should.equal("https://youtube.com/watch?v=123")
    Error(_) -> should.fail()
  }
}

pub fn validate_video_url_invalid_protocol_test() {
  handlers.validate_video_url("ftp://example.com/video")
  |> should.be_error()
}

pub fn validate_video_url_empty_error_message_test() {
  case handlers.validate_video_url("") {
    Error(msg) -> msg |> should.equal("URL cannot be empty")
    Ok(_) -> should.fail()
  }
}

pub fn validate_video_url_no_protocol_error_message_test() {
  case handlers.validate_video_url("example.com") {
    Error(msg) -> msg |> should.equal("URL must start with http:// or https://")
    Ok(_) -> should.fail()
  }
}

// =============================================================================
// Handler Tests: create_job
// =============================================================================

/// Test: create_job validates URL format before inserting
pub fn create_job_validates_url_format_test() {
  let #(conn, ctx) = setup_test_db("create_job_validates")

  // Create a POST request with an invalid URL (no protocol)
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([#("url", "youtube.com/watch?v=123")])

  let response = handlers.create_job(request, ctx)

  // Should return 400 Bad Request
  response.status |> should.equal(400)

  // Response should contain error message about URL format
  let body = simulate.read_body(response)
  body |> string.contains("Invalid URL") |> should.be_true()
  body |> string.contains("URL must start with http://") |> should.be_true()

  cleanup_test_db(conn, "create_job_validates")
}

/// Test: create_job rejects empty URL with error page
pub fn create_job_rejects_empty_url_test() {
  let #(conn, ctx) = setup_test_db("create_job_empty_url")

  // Create a POST request with empty URL
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([#("url", "")])

  let response = handlers.create_job(request, ctx)

  // Should return 400 Bad Request
  response.status |> should.equal(400)

  // Response should contain error message about empty URL
  let body = simulate.read_body(response)
  body |> string.contains("Invalid URL") |> should.be_true()
  body |> string.contains("URL cannot be empty") |> should.be_true()

  cleanup_test_db(conn, "create_job_empty_url")
}

/// Test: create_job rejects missing URL field with error page
pub fn create_job_rejects_missing_url_test() {
  let #(conn, ctx) = setup_test_db("create_job_missing_url")

  // Create a POST request without URL field
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([])

  let response = handlers.create_job(request, ctx)

  // Should return 400 Bad Request
  response.status |> should.equal(400)

  // Response should contain error message about missing URL
  let body = simulate.read_body(response)
  body |> string.contains("Missing URL") |> should.be_true()
  body |> string.contains("URL is required") |> should.be_true()

  cleanup_test_db(conn, "create_job_missing_url")
}

/// Test: create_job creates job and redirects to dashboard
pub fn create_job_creates_and_redirects_test() {
  let #(conn, ctx) = setup_test_db("create_job_success")

  // Create a POST request with valid URL
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([
      #("url", "https://example.com/queued-video"),
    ])

  let response = handlers.create_job(request, ctx)

  // Should return 303 See Other (redirect)
  response.status |> should.equal(303)

  // Should redirect to the visible queue
  response
  |> response.get_header("location")
  |> should.equal(Ok("/queue"))

  // Verify job was inserted into database
  let jobs = case repo.list_jobs(conn, None) {
    Ok(j) -> j
    Error(_) -> panic as "Failed to list jobs"
  }

  list.length(jobs) |> should.equal(1)

  let job = case list.first(jobs) {
    Ok(j) -> j
    Error(_) -> panic as "No job found"
  }

  job.url |> should.equal("https://example.com/queued-video")
  job.status |> should.equal(core_types.Pending)

  cleanup_test_db(conn, "create_job_success")
}

/// Test: create_job trims whitespace from URL
pub fn create_job_trims_whitespace_test() {
  let #(conn, ctx) = setup_test_db("create_job_trim")

  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([#("url", "  https://example.com/video  ")])

  let response = handlers.create_job(request, ctx)

  response.status |> should.equal(303)

  // Verify URL was trimmed
  let jobs = case repo.list_jobs(conn, None) {
    Ok(j) -> j
    Error(_) -> panic as "Failed to list jobs"
  }

  let job = case list.first(jobs) {
    Ok(j) -> j
    Error(_) -> panic as "No job found"
  }

  job.url |> should.equal("https://example.com/video")

  cleanup_test_db(conn, "create_job_trim")
}

pub fn youtube_requests_use_one_idempotent_subscription_coordinator_test() {
  let root = "/tmp/test_handlers_youtube_coordinator"
  let _ = simplifile.delete_all([root])
  let _ = simplifile.create_directory_all(root <> "/ytdl-sub")
  let channels_file = root <> "/ytdl-sub/channels.txt"
  let _ = simplifile.write(channels_file, "https://www.youtube.com/@Fireship\n")
  let previous = envoy.get("DATA_DIR")
  envoy.set("DATA_DIR", root)
  let #(conn, ctx) = setup_test_db("youtube_coordinator")
  let manager = process.new_subject()
  let ctx = middleware.Context(..ctx, subscription_manager: Some(manager))
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([
      #("url", "https://www.youtube.com/watch?v=dQw4w9WgXcQ"),
    ])
  handlers.create_job(request, ctx)
  |> response.get_header("location")
  |> should.equal(Ok("/subscriptions"))
  process.receive(manager, 100) |> should.be_ok()
  let before =
    simplifile.read(root <> "/ytdl-sub/desired-channels.txt") |> should.be_ok()
  handlers.create_job(request, ctx).status |> should.equal(303)
  simplifile.read(root <> "/ytdl-sub/desired-channels.txt")
  |> should.equal(Ok(before))
  process.receive(manager, 10) |> should.be_error()
  repo.list_jobs(conn, None) |> should.equal(Ok([]))
  ytdl_sub.read_channels(root <> "/ytdl-sub/desired-channels.txt")
  |> should.be_ok()
  |> list.length
  |> should.equal(2)
  case previous {
    Ok(value) -> envoy.set("DATA_DIR", value)
    Error(_) -> envoy.unset("DATA_DIR")
  }
  let _ = cleanup_test_db(conn, "youtube_coordinator")
  let _ = simplifile.delete_all([root])
  Nil
}

// =============================================================================
// Handler Tests: dashboard
// =============================================================================

/// Test: dashboard returns all jobs sorted by created_at
pub fn dashboard_returns_all_jobs_sorted_test() {
  let #(conn, ctx) = setup_test_db("dashboard_sorted")

  // Insert multiple jobs with different timestamps
  let job1 = core_types.new_job_id("test-job-1")
  let job2 = core_types.new_job_id("test-job-2")
  let job3 = core_types.new_job_id("test-job-3")

  case repo.insert_job(conn, job1, "https://example.com/1", 1000) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to insert job1"
  }
  case repo.insert_job(conn, job2, "https://example.com/2", 2000) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to insert job2"
  }
  case repo.insert_job(conn, job3, "https://example.com/3", 3000) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to insert job3"
  }

  let request = simulate.request(http.Get, "/")
  let response = handlers.dashboard(request, ctx)

  // Should return 200 OK
  response.status |> should.equal(200)

  // Should have HTML content-type
  response
  |> response.get_header("content-type")
  |> should.equal(Ok("text/html; charset=utf-8"))

  // Response should contain all job URLs
  let body = simulate.read_body(response)
  body |> string.contains("example.com/1") |> should.be_true()
  body |> string.contains("example.com/2") |> should.be_true()
  body |> string.contains("example.com/3") |> should.be_true()

  cleanup_test_db(conn, "dashboard_sorted")
}

/// Test: dashboard works with empty database
pub fn dashboard_empty_database_test() {
  let #(conn, ctx) = setup_test_db("dashboard_empty")

  let request = simulate.request(http.Get, "/")
  let response = handlers.dashboard(request, ctx)

  response.status |> should.equal(200)

  // Should still render the page successfully
  response
  |> response.get_header("content-type")
  |> should.equal(Ok("text/html; charset=utf-8"))

  cleanup_test_db(conn, "dashboard_empty")
}

// =============================================================================
// Handler Tests: get_job (job detail)
// =============================================================================

/// Test: job detail returns 404 for unknown job_id
/// Note: Current implementation just redirects to dashboard, but this tests the expected behavior
pub fn get_job_redirects_to_dashboard_test() {
  let #(conn, ctx) = setup_test_db("get_job_redirect")

  let request = simulate.request(http.Get, "/jobs/unknown-job-id")
  let response = handlers.get_job(request, ctx, "unknown-job-id")

  // Current implementation redirects to dashboard (303)
  response.status |> should.equal(303)

  response
  |> response.get_header("location")
  |> should.equal(Ok("/"))

  cleanup_test_db(conn, "get_job_redirect")
}

/// Test: get_job redirects for any job_id (current implementation)
pub fn get_job_redirects_for_valid_job_test() {
  let #(conn, ctx) = setup_test_db("get_job_valid")

  // Insert a job
  let job_id = core_types.new_job_id("test-job-123")
  case repo.insert_job(conn, job_id, "https://example.com", 1000) {
    Ok(_) -> Nil
    Error(_) -> panic as "Failed to insert job"
  }

  let request = simulate.request(http.Get, "/jobs/test-job-123")
  let response = handlers.get_job(request, ctx, "test-job-123")

  // Should redirect to dashboard
  response.status |> should.equal(303)

  cleanup_test_db(conn, "get_job_valid")
}

// =============================================================================
// Handler Tests: subscriptions (subscription_config GET)
// =============================================================================

/// Test: subscription_config GET renders form with current config
pub fn subscriptions_renders_config_form_test() {
  let #(conn, ctx) = setup_test_db("subscriptions_get")

  let request = simulate.request(http.Get, "/subscriptions")
  let response = handlers.subscriptions(request, ctx)

  // Should return 200 OK
  response.status |> should.equal(200)

  // Should have HTML content-type
  response
  |> response.get_header("content-type")
  |> should.equal(Ok("text/html; charset=utf-8"))

  // Response should contain form elements for subscription config
  let body = simulate.read_body(response)
  // Check for key form elements
  body |> string.contains("enabled") |> should.be_true()
  body |> string.contains("poll_interval") |> should.be_true()
  body |> string.contains("ytdl-sub") |> should.be_true()
  body |> string.contains("Subscriptions") |> should.be_true()
  body |> string.contains("href=\"/subscriptions\"") |> should.be_true()
  body |> string.contains("class=\"nav-item active\"") |> should.be_true()
  body |> string.contains("name=\"days\"") |> should.be_true()
  body |> string.contains("name=\"workers\"") |> should.be_true()
  body |> string.contains("id=\"subscription-live\"") |> should.be_true()
  body |> string.contains("setInterval(refreshLive, 4000)") |> should.be_true()
  body |> string.contains("fetch('/subscriptions/feed'") |> should.be_true()
  body |> string.contains("let liveInFlight = false") |> should.be_true()
  body
  |> string.contains("action=\"/subscriptions/channels\"")
  |> should.be_true()
  body |> string.contains("name=\"channel_text\"") |> should.be_true()
  body
  |> string.contains("action=\"/subscriptions/channels/add\"")
  |> should.be_true()
  body |> string.contains("name=\"channel_url\"") |> should.be_true()

  cleanup_test_db(conn, "subscriptions_get")
}

/// A committed subscription appears promptly with its original video title.
pub fn subscriptions_feed_uses_video_title_test() {
  let #(conn, ctx) = setup_test_db("subscriptions_feed_title")
  let media_path = "/tmp/test_subscription_feed_meta.mp4"
  let sidecar_path = media_path <> ".info.json"
  let _ =
    simplifile.write(
      sidecar_path,
      "{\"title\":\"The actual video title\",\"channel\":\"Sample Channel\",\"duration\":83,\"thumbnail\":\"https://example.com/thumb.jpg\",\"webpage_url\":\"https://www.youtube.com/watch?v=dQw4w9WgXcQ\",\"id\":\"dQw4w9WgXcQ\"}",
    )
  let video =
    DiscoveredVideo(
      video_id: "dQw4w9WgXcQ",
      channel_id: None,
      channel_name: Some("Sample Channel"),
      title: "episode filename title",
      url: "file://" <> media_path,
      published_at: None,
      duration_seconds: None,
      thumbnail_url: None,
    )
  let _ = subscription_repo.mark_seen(conn, video, True, None, None, 1000)

  let response =
    handlers.subscriptions_feed(
      simulate.request(http.Get, "/subscriptions/feed"),
      ctx,
    )
  let body = simulate.read_body(response)

  response.status |> should.equal(200)
  body |> string.contains("The actual video title") |> should.be_true()
  body |> string.contains("Sample Channel") |> should.be_true()
  body
  |> string.contains("https://www.youtube.com/watch?v=dQw4w9WgXcQ")
  |> should.be_true()
  body |> string.contains("1:23") |> should.be_true()
  body |> string.contains("https://example.com/thumb.jpg") |> should.be_true()
  body
  |> string.contains("file:///tmp/test_subscription_feed_meta.mp4")
  |> should.be_false()

  let _ = simplifile.delete(sidecar_path)
  cleanup_test_db(conn, "subscriptions_feed_title")
}

pub fn subscriptions_progress_shows_phase_totals_and_active_downloads_test() {
  let progress = [
    Snapshot(
      key: "recent-alpha",
      channel: "Alpha Channel",
      phase: "recent",
      status: "completed",
      message: "Video saved",
      percent: Some(100),
      started_at: 100,
      updated_at: 110,
      phase_total: 2,
    ),
    Snapshot(
      key: "recent-beta",
      channel: "Beta Channel",
      phase: "recent",
      status: "running",
      message: "Downloading latest upload",
      percent: Some(42),
      started_at: 105,
      updated_at: 111,
      phase_total: 2,
    ),
    Snapshot(
      key: "backfill-alpha",
      channel: "Alpha Channel",
      phase: "backfill",
      status: "running",
      message: "Downloading archive upload",
      percent: None,
      started_at: 112,
      updated_at: 112,
      phase_total: 3,
    ),
  ]
  let status =
    SubscriptionStatus(
      enabled: True,
      last_poll_at: None,
      next_poll_at: None,
      last_result: None,
      is_polling: True,
    )
  let html =
    templates.subscription_live_fragment(status, progress, 63)
    |> to_document_string

  html |> string.contains("1 / 2 finished") |> should.be_true()
  html |> string.contains("0 / 3 finished") |> should.be_true()
  html |> string.contains("Beta Channel") |> should.be_true()
  html |> string.contains("Downloading latest upload · 42%") |> should.be_true()
  html |> string.contains("Alpha Channel") |> should.be_true()
  html
  |> string.contains("63 completed videos in your library")
  |> should.be_true()
}

/// Test: subscriptions page shows default config when none exists
pub fn subscriptions_shows_default_config_test() {
  let #(conn, ctx) = setup_test_db("subscriptions_default")

  let request = simulate.request(http.Get, "/subscriptions")
  let response = handlers.subscriptions(request, ctx)

  response.status |> should.equal(200)

  // Should render successfully even with default config
  let body = simulate.read_body(response)
  body |> string.contains("Subscriptions") |> should.be_true()

  cleanup_test_db(conn, "subscriptions_default")
}

// =============================================================================
// Health endpoint tests
// =============================================================================

/// Test health endpoint returns 200 with database connected
pub fn health_endpoint_success_test() {
  let #(conn, ctx) = setup_test_db("health_success")

  let request = simulate.request(http.Get, "/health")
  let response = handlers.health(request, ctx)

  // Should return 200 status
  response.status |> should.equal(200)

  // Should have JSON content type
  response
  |> response.get_header("content-type")
  |> should.equal(Ok("application/json"))

  // Response body should contain status and database fields
  let body = simulate.read_body(response)
  body |> string.contains("\"status\"") |> should.be_true()
  body |> string.contains("\"ok\"") |> should.be_true()
  body |> string.contains("\"database\"") |> should.be_true()
  body |> string.contains("\"connected\"") |> should.be_true()

  cleanup_test_db(conn, "health_success")
}

pub fn health_detects_unresponsive_scheduler_with_connected_database_test() {
  let #(conn, ctx) = setup_test_db("health_hung_scheduler")
  let hung = process.new_subject()
  let ctx = middleware.Context(..ctx, subscription_manager: Some(hung))
  let response = handlers.health(simulate.request(http.Get, "/health"), ctx)
  response.status |> should.equal(503)
  let body = simulate.read_body(response)
  body |> string.contains("\"database\":\"connected\"") |> should.be_true()
  body |> string.contains("\"scheduler\":\"unresponsive\"") |> should.be_true()
  cleanup_test_db(conn, "health_hung_scheduler")
}

// Note: Testing disconnected database is not feasible with SQLite in-process
// because using a closed connection causes a BEAM-level badarg that isn't
// caught by Result types. In production, connection failures would typically
// occur during connection establishment, not after closure.

pub fn queue_keeps_pending_and_downloading_jobs_and_refreshes_test() {
  let #(conn, ctx) = setup_test_db("queue_states")
  list.each(
    [
      #("pending", core_types.Pending),
      #("active", core_types.Downloading(47)),
      #("complete", core_types.Completed),
      #("failed", core_types.Failed("fixture failure")),
    ],
    fn(item) {
      let id = core_types.new_job_id(item.0)
      repo.insert_job(conn, id, "https://fixture.invalid/" <> item.0, 1)
      |> should.be_ok()
      repo.update_status(conn, id, item.1, 2) |> should.be_ok()
    },
  )
  let page =
    handlers.queue(simulate.request(http.Get, "/queue"), ctx)
    |> simulate.read_body
  page |> string.contains("fixture.invalid/pending") |> should.be_true()
  page |> string.contains("fixture.invalid/active") |> should.be_true()
  page |> string.contains("47%") |> should.be_true()
  page |> string.contains("fixture.invalid/complete") |> should.be_false()
  page |> string.contains("fixture.invalid/failed") |> should.be_false()
  page |> string.contains("location.reload()") |> should.be_true()
  cleanup_test_db(conn, "queue_states")
}

pub fn history_filters_apply_to_rows_and_active_tab_test() {
  let #(conn, ctx) = setup_test_db("history_filters")
  list.each(
    [
      #("complete", core_types.Completed),
      #("failed", core_types.Failed("fixture failure")),
      #("active", core_types.Downloading(13)),
    ],
    fn(item) {
      let id = core_types.new_job_id(item.0)
      repo.insert_job(conn, id, "https://fixture.invalid/" <> item.0, 1)
      |> should.be_ok()
      repo.update_status(conn, id, item.1, 2) |> should.be_ok()
    },
  )
  list.each(
    [
      #("completed", True, False),
      #("failed", False, True),
      #("all", True, True),
      #("invalid", True, True),
    ],
    fn(item) {
      let page =
        handlers.history(
          simulate.request(http.Get, "/history?filter=" <> item.0),
          ctx,
        )
        |> simulate.read_body
      page
      |> string.contains("fixture.invalid/complete")
      |> should.equal(item.1)
      page |> string.contains("fixture.invalid/failed") |> should.equal(item.2)
      page |> string.contains("fixture.invalid/active") |> should.be_false()
      page |> string.contains("aria-current=\"page\"") |> should.be_true()
    },
  )
  cleanup_test_db(conn, "history_filters")
}

pub fn invalid_batch_preserves_every_line_and_inserts_nothing_test() {
  let #(conn, ctx) = setup_test_db("batch_atomic_validation")
  let urls =
    "https://example.com/valid\n\nnot-a-url\nhttps://example.com/also-valid"
  let response =
    simulate.request(http.Post, "/jobs/batch")
    |> simulate.form_body([#("urls", urls)])
    |> handlers.create_batch_jobs(ctx)
  response.status |> should.equal(400)
  let page = simulate.read_body(response)
  page |> string.contains("Line 3:") |> should.be_true()
  page |> string.contains("No links were added") |> should.be_true()
  page |> string.contains(urls) |> should.be_true()
  repo.list_jobs(conn, None) |> should.equal(Ok([]))
  cleanup_test_db(conn, "batch_atomic_validation")
}

pub fn valid_batch_queues_all_other_site_urls_test() {
  let #(conn, ctx) = setup_test_db("batch_valid")
  let response =
    simulate.request(http.Post, "/jobs/batch")
    |> simulate.form_body([
      #("urls", "https://example.com/one\n\n https://example.com/two "),
    ])
    |> handlers.create_batch_jobs(ctx)
  response.status |> should.equal(303)
  response |> response.get_header("location") |> should.equal(Ok("/queue"))
  repo.list_jobs(conn, None) |> should.be_ok() |> list.length |> should.equal(2)
  cleanup_test_db(conn, "batch_valid")
}

pub fn malformed_http_urls_are_rejected_before_queueing_test() {
  let #(conn, ctx) = setup_test_db("url_structure")
  list.each(
    [
      "https://",
      "https:///path",
      "https://example.com/a b",
      "https://example.com/one\nhttps://example.com/two",
    ],
    fn(url) {
      let response =
        simulate.request(http.Post, "/jobs")
        |> simulate.form_body([#("url", url)])
        |> handlers.create_job(ctx)
      response.status |> should.equal(400)
    },
  )
  repo.list_jobs(conn, None) |> should.equal(Ok([]))
  cleanup_test_db(conn, "url_structure")
}

fn custom_download_settings() -> List(#(String, String)) {
  [
    #("output_directory", "/tmp/Video Puller custom downloads"),
    #("format", "best[height<=720]"),
    #("max_filesize", "750M"),
    #("audio_only", "true"),
    #("audio_format", "opus"),
    #("allow_playlist", "true"),
    #("download_timeout_minutes", "11"),
    #("rate_limit_delay_ms", "750"),
    #("bandwidth_limit", "2M"),
  ]
}

pub fn settings_save_persists_all_fields_and_renders_feedback_test() {
  let #(conn, ctx) = setup_test_db("settings_roundtrip")
  let saved =
    simulate.request(http.Post, "/settings")
    |> simulate.form_body(custom_download_settings())
    |> handlers.update_settings(ctx)
  saved
  |> response.get_header("location")
  |> should.equal(Ok("/settings?saved=true"))
  let config = repo.get_download_config(conn) |> should.be_ok()
  config.output_directory |> should.equal("/tmp/Video Puller custom downloads")
  config.format |> should.equal("best[height<=720]")
  config.max_filesize |> should.equal("750M")
  config.audio_only |> should.be_true()
  config.audio_format |> should.equal(ytdlp.OPUS)
  config.allow_playlist |> should.be_true()
  config.download_timeout_ms |> should.equal(660_000)
  config.rate_limit_delay_ms |> should.equal(750)
  config.bandwidth_limit |> should.equal("2M")
  config.use_channel_folders |> should.be_false()
  let page =
    handlers.settings(simulate.request(http.Get, "/settings?saved=true"), ctx)
    |> simulate.read_body
  page |> string.contains("Download settings saved") |> should.be_true()
  let download =
    handlers.dashboard(simulate.request(http.Get, "/download"), ctx)
    |> simulate.read_body
  download |> string.contains(config.output_directory) |> should.be_true()
  download |> string.contains(ctx.output_directory) |> should.be_false()
  cleanup_test_db(conn, "settings_roundtrip")
}

pub fn invalid_settings_preserve_draft_and_do_not_change_database_test() {
  let #(conn, ctx) = setup_test_db("settings_validation")
  let before = repo.get_download_config(conn) |> should.be_ok()
  list.each(
    [
      #("max_filesize", "not-a-size"),
      #("max_filesize", "0G"),
      #("bandwidth_limit", "-2M"),
      #("download_timeout_minutes", "0"),
      #("download_timeout_minutes", "eleven"),
      #("rate_limit_delay_ms", "10001"),
      #("audio_format", "unsupported"),
      #("format", ""),
    ],
    fn(invalid) {
      let fields =
        custom_download_settings()
        |> list.map(fn(pair) {
          case pair.0 == invalid.0 {
            True -> invalid
            False -> pair
          }
        })
      let response =
        simulate.request(http.Post, "/settings")
        |> simulate.form_body(fields)
        |> handlers.update_settings(ctx)
      response.status |> should.equal(400)
      let page = simulate.read_body(response)
      page
      |> string.contains("Your settings have not changed")
      |> should.be_true()
      page
      |> string.contains("Video Puller custom downloads")
      |> should.be_true()
      page |> string.contains(invalid.1) |> should.be_true()
      repo.get_download_config(conn) |> should.equal(Ok(before))
    },
  )
  cleanup_test_db(conn, "settings_validation")
}

pub fn open_folder_uses_saved_directory_and_reports_missing_path_test() {
  let #(conn, ctx) = setup_test_db("folder_latest_config")
  let path = "/tmp/video_puller_missing_folder_for_handler_test"
  let _ = simplifile.delete_all([path])
  repo.update_download_config(
    conn,
    ytdlp.DownloadConfig(..ytdlp.default_config(), output_directory: path),
    1,
  )
  |> should.be_ok()
  let response =
    handlers.open_folder(simulate.request(http.Post, "/open-folder"), ctx)
  response.status |> should.equal(400)
  let page = simulate.read_body(response)
  page |> string.contains(path) |> should.be_true()
  page
  |> string.contains("does not exist or cannot be read")
  |> should.be_true()
  cleanup_test_db(conn, "folder_latest_config")
}

pub fn jellyfin_manual_youtube_uses_saved_channels_and_explicit_start_test() {
  let root = "/tmp/test_handlers_jellyfin_manual_youtube"
  let _ = simplifile.delete_all([root])
  simplifile.create_directory_all(root <> "/ytdl-sub") |> should.be_ok()
  simplifile.write(root <> "/ytdl-sub/channels.txt", "") |> should.be_ok()
  let previous =
    list.map(["MEDIA_SERVER", "DATA_DIR"], fn(name) { #(name, envoy.get(name)) })
  envoy.set("MEDIA_SERVER", "jellyfin")
  envoy.set("DATA_DIR", root)
  let #(conn, base_ctx) = setup_test_db("jellyfin_manual_youtube")
  let manager = process.new_subject()
  let ctx = middleware.Context(..base_ctx, subscription_manager: Some(manager))
  subscription_repo.update_config(conn, SubscriptionConfig(False, 93, None), 1)
  |> should.be_ok()
  let request =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([#("url", "https://www.youtube.com/@fixture")])
  handlers.create_job(request, ctx)
  |> response.get_header("location")
  |> should.equal(Ok("/subscriptions?notice=channel-added"))
  subscription_repo.get_config(conn)
  |> should.equal(Ok(SubscriptionConfig(False, 93, None)))
  process.receive(manager, 100)
  |> should.equal(Ok(subscription_manager.ReloadChannels))
  let started =
    simulate.request(http.Post, "/jobs")
    |> simulate.form_body([
      #("url", "https://www.youtube.com/@fixture"),
      #("start_downloads", "true"),
    ])
    |> handlers.create_job(ctx)
  started
  |> response.get_header("location")
  |> should.equal(Ok("/subscriptions?notice=channel-started"))
  subscription_repo.get_config(conn)
  |> should.equal(Ok(SubscriptionConfig(True, 93, None)))
  process.receive(manager, 100)
  |> should.equal(
    Ok(subscription_manager.UpdateConfig(SubscriptionConfig(True, 93, None))),
  )
  process.receive(manager, 100) |> should.equal(Ok(subscription_manager.Poll))
  repo.list_jobs(conn, None) |> should.equal(Ok([]))
  channel_import.read_desired_channels(root <> "/ytdl-sub/channels.txt")
  |> should.be_ok()
  |> list.length
  |> should.equal(1)
  let invalid_batch =
    simulate.request(http.Post, "/jobs/batch")
    |> simulate.form_body([
      #("urls", "https://www.youtube.com/@must-not-be-added\nwrong"),
      #("start_downloads", "true"),
    ])
    |> handlers.create_batch_jobs(ctx)
  invalid_batch.status |> should.equal(400)
  channel_import.read_desired_channels(root <> "/ytdl-sub/channels.txt")
  |> should.be_ok()
  |> list.length
  |> should.equal(1)
  process.receive(manager, 10) |> should.be_error()
  list.each(previous, fn(saved) {
    case saved.1 {
      Ok(value) -> envoy.set(saved.0, value)
      Error(_) -> envoy.unset(saved.0)
    }
  })
  let _ = cleanup_test_db(conn, "jellyfin_manual_youtube")
  let _ = simplifile.delete_all([root])
  Nil
}

pub fn invalid_subscription_schedule_is_rejected_without_saving_test() {
  let #(conn, ctx) = setup_test_db("subscription_schedule_validation")
  let before = subscription_repo.get_config(conn) |> should.be_ok()
  list.each(["0", "-1", "never"], fn(value) {
    let response =
      simulate.request(http.Post, "/subscriptions/settings")
      |> simulate.form_body([
        #("enabled", "true"),
        #("poll_interval_minutes", value),
      ])
      |> handlers.update_subscription_config(ctx)
    response.status |> should.equal(400)
    subscription_repo.get_config(conn) |> should.equal(Ok(before))
  })
  cleanup_test_db(conn, "subscription_schedule_validation")
}

pub fn show_in_folder_reports_missing_file_with_history_recovery_test() {
  let #(conn, ctx) = setup_test_db("show_missing_file")
  let id = core_types.new_job_id("moved-video")
  let path = "/tmp/video_puller_moved_file_fixture.mp4"
  let _ = simplifile.delete(path)
  repo.insert_job(conn, id, "https://example.com/moved-video", 1)
  |> should.be_ok()
  repo.update_status(conn, id, core_types.Completed, 2) |> should.be_ok()
  repo.update_path(conn, id, path, 2) |> should.be_ok()
  let response =
    simulate.request(http.Post, "/show-in-folder")
    |> simulate.form_body([#("path", path)])
    |> handlers.show_in_folder(ctx)
  response.status |> should.equal(404)
  let page = simulate.read_body(response)
  page
  |> string.contains("no longer exists or cannot be accessed")
  |> should.be_true()
  page |> string.contains(path) |> should.be_true()
  page |> string.contains("Return to download history") |> should.be_true()
  page |> string.contains("https://example.com/moved-video") |> should.be_true()
  repo.list_jobs(conn, None) |> should.be_ok() |> list.length |> should.equal(1)
  cleanup_test_db(conn, "show_missing_file")
}
