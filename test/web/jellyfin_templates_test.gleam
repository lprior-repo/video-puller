import domain/core_types.{JobId, Pending, VideoJob}
import domain/subscription_types.{SeenVideo, SubscriptionConfig}
import engine/subscription_settings.{Settings}
import engine/ytdlp
import envoy
import gleam/option.{None, Some}
import gleam/string
import gleeunit/should
import lustre/element.{to_document_string}
import web/templates.{DownloadDraft, FeedCard, FormNotice}

fn with_jellyfin(run: fn() -> Nil) {
  let previous = envoy.get("MEDIA_SERVER")
  envoy.set("MEDIA_SERVER", "jellyfin")
  run()
  case previous {
    Ok(value) -> envoy.set("MEDIA_SERVER", value)
    Error(_) -> envoy.unset("MEDIA_SERVER")
  }
}

pub fn manual_forms_preserve_invalid_draft_and_only_offer_supported_controls_test() {
  with_jellyfin(fn() {
    let page =
      templates.dashboard_page_with_feedback(
        [],
        "D:/Media/Downloads",
        DownloadDraft("", "https://example.org/video\n<invalid>", False),
        Some(FormNotice(True, "Line 2 is invalid. No links were added.")),
      )
      |> to_document_string
    page |> string.contains("Download a video") |> should.be_true()
    page |> string.contains("for=\"manual-url\"") |> should.be_true()
    page |> string.contains("for=\"manual-urls\"") |> should.be_true()
    page |> string.contains("class=\"manual-batch\" open") |> should.be_true()
    page
    |> string.contains("https://example.org/video\n&lt;invalid&gt;")
    |> should.be_true()
    page |> string.contains("<invalid>") |> should.be_false()
    page |> string.contains("No links were added.") |> should.be_true()
    page |> string.contains("data-unchecked=\"true\"") |> should.be_true()
    page
    |> string.contains("all your saved YouTube channels")
    |> should.be_true()
    page |> string.contains("name=\"quality\"") |> should.be_false()
    page |> string.contains("name=\"audio_only\"") |> should.be_false()
    page |> string.contains("name=\"allow_playlist\"") |> should.be_false()
  })
}

pub fn settings_preserve_raw_invalid_values_and_explain_their_scope_test() {
  with_jellyfin(fn() {
    let page =
      templates.settings_page_with_feedback(
        ytdlp.default_config(),
        "fixture",
        Some([
          #("output_directory", "D:/New Media/Downloads"),
          #("max_filesize", "not-a-size"),
          #("audio_format", "unsupported"),
          #("audio_only", "true"),
        ]),
        Some(FormNotice(True, "Choose a supported audio format.")),
      )
      |> to_document_string
    page
    |> string.contains("value=\"D:/New Media/Downloads\"")
    |> should.be_true()
    page |> string.contains("value=\"not-a-size\"") |> should.be_true()
    page
    |> string.contains("selected value=\"unsupported\"")
    |> should.be_true()
    page
    |> string.contains("Unsupported value: unsupported")
    |> should.be_true()
    page
    |> string.contains("do not change YouTube subscriptions")
    |> should.be_true()
    page
    |> string.contains("href=\"/subscriptions#subscription-controls\"")
    |> should.be_true()
    page |> string.contains("for=\"audio_only\"") |> should.be_true()
    page |> string.contains("id=\"audio_only\"") |> should.be_true()
    page |> string.contains("role=\"alert\"") |> should.be_true()
  })
}

pub fn subscription_settings_keep_nonstandard_interval_and_accessible_labels_test() {
  let page =
    templates.subscription_settings_form(
      SubscriptionConfig(
        enabled: False,
        poll_interval_minutes: 93,
        last_poll_at: None,
      ),
      Settings(workers: 1, days: 0, skip_restricted: True),
    )
    |> to_document_string
  page |> string.contains("selected value=\"93\"") |> should.be_true()
  page |> string.contains("Every 93 minutes (current)") |> should.be_true()
  page |> string.contains("for=\"subscription-enabled\"") |> should.be_true()
  page |> string.contains("id=\"subscription-enabled\"") |> should.be_true()
  page |> string.contains("for=\"subscription-interval\"") |> should.be_true()
  page |> string.contains("id=\"subscription-interval\"") |> should.be_true()
  page
  |> string.contains("automatically removes older managed channel videos")
  |> should.be_true()
}

pub fn pending_queue_refreshes_until_work_can_advance_test() {
  let job =
    VideoJob(
      id: JobId("pending"),
      url: "https://example.org/video",
      status: Pending,
      path: None,
      title: None,
      thumbnail_url: None,
      duration_seconds: None,
      format_code: None,
      created_at: 1,
      updated_at: 1,
    )
  let pending = templates.queue_page([job]) |> to_document_string
  let empty = templates.queue_page([]) |> to_document_string
  pending |> string.contains("location.reload()") |> should.be_true()
  empty |> string.contains("location.reload()") |> should.be_false()
}

pub fn jellyfin_feed_names_both_item_links_and_original_fallback_test() {
  with_jellyfin(fn() {
    let video =
      SeenVideo(
        video_id: "abc123DEF_-",
        channel_id: None,
        channel_name: Some("Example channel"),
        title: "Example title",
        url: "https://www.youtube.com/watch?v=abc123DEF_-",
        published_at: None,
        duration_seconds: None,
        thumbnail_url: None,
        first_seen_at: 1,
        downloaded: True,
        skipped: False,
        skip_reason: None,
        job_id: None,
      )
    let original =
      templates.subscription_feed_list([FeedCard(video, None, None, None)])
      |> to_document_string
    original
    |> string.contains("aria-label=\"Open original on YouTube: Example title\"")
    |> should.be_true()
    original |> string.contains("YouTube original ↗") |> should.be_true()
    original |> string.contains("feed-source-link") |> should.be_true()
    let item =
      templates.subscription_feed_list([
        FeedCard(
          video,
          Some("http://127.0.0.1:8096/web/index.html#!/details?id=abc"),
          None,
          None,
        ),
      ])
      |> to_document_string
    item
    |> string.contains("aria-label=\"Open in Jellyfin: Example title\"")
    |> should.be_true()
    item |> string.contains("Open in Jellyfin ↗") |> should.be_true()
    item |> string.contains("YouTube original ↗") |> should.be_true()
    let empty = templates.subscription_feed_list([]) |> to_document_string
    empty |> string.contains("Download status") |> should.be_true()
    empty |> string.contains("Refresh Now") |> should.be_false()
  })
}
