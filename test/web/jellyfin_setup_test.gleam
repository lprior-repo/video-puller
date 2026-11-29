import core/subscription_manager
import domain/subscription_types.{SubscriptionConfig, SubscriptionStatus}
import engine/channel_import
import engine/subscription_settings
import engine/ytdl_sub
import envoy
import gleam/bit_array
import gleam/erlang/process.{type Subject}
import gleam/http
import gleam/http/response
import gleam/list
import gleam/option.{None, Some}
import gleam/string
import gleeunit/should
import infra/db
import infra/migrator
import infra/subscription_repo
import lustre/element
import simplifile
import web/handlers
import web/jellyfin_setup
import web/middleware
import wisp/simulate

fn with_context(name: String, run: fn(middleware.Context, String) -> Nil) {
  let root = "/tmp/test_jellyfin_setup_" <> name
  let _ = simplifile.delete_all([root])
  simplifile.create_directory_all(root <> "/ytdl-sub") |> should.be_ok()
  simplifile.create_directory_all(root <> "/Media Files/日本語/library")
  |> should.be_ok()
  simplifile.write(root <> "/ytdl-sub/channels.txt", "") |> should.be_ok()
  let names = [
    "MEDIA_SERVER",
    "DATA_DIR",
    "LIBRARY_DIR",
    "JELLYFIN_DELETE_WATCHED",
  ]
  let previous = list.map(names, fn(name) { #(name, envoy.get(name)) })
  envoy.set("MEDIA_SERVER", "jellyfin")
  envoy.set("DATA_DIR", root)
  envoy.set("LIBRARY_DIR", root <> "/Media Files/日本語/library")
  envoy.set("JELLYFIN_DELETE_WATCHED", "false")
  let conn = db.init_db(root <> "/state.db") |> should.be_ok()
  migrator.run_migrations(conn) |> should.be_ok()
  let ctx = middleware.new_context(conn, "priv/static", root <> "/downloads")
  run(ctx, root)
  db.close(conn) |> should.be_ok()
  list.each(previous, fn(saved) {
    case saved.1 {
      Ok(value) -> envoy.set(saved.0, value)
      Error(_) -> envoy.unset(saved.0)
    }
  })
  let _ = simplifile.delete_all([root])
  Nil
}

pub fn first_run_renders_exact_path_file_options_and_truthful_controls_test() {
  with_context("first_run", fn(ctx, root) {
    let page =
      handlers.subscriptions(simulate.request(http.Get, "/"), ctx)
      |> simulate.read_body
    page |> string.contains("Video Puller - Your library") |> should.be_true()
    page |> string.contains("flex-layout app-jellyfin") |> should.be_true()
    page
    |> string.contains(root <> "/Media Files/日本語/library")
    |> should.be_true()
    page |> string.contains("id=\"copy-library-path\"") |> should.be_true()
    page |> string.contains("Add &amp; start downloads") |> should.be_true()
    page |> string.contains("Use a subscriptions file") |> should.be_true()
    page
    |> string.contains("href=\"/subscriptions/template.txt\"")
    |> should.be_true()
    page
    |> string.contains("action=\"/subscriptions/channels/upload\"")
    |> should.be_true()
    page
    |> string.contains("action=\"/subscriptions/poll\"")
    |> should.be_false()
    page
    |> string.contains("id=\"subscription-controls\" open")
    |> should.be_false()
    page |> string.contains("Jellyfin connected") |> should.be_false()
    page
    |> string.contains("Automatic watched-video deletion is off.")
    |> should.be_true()
  })
}

pub fn empty_desired_file_is_an_error_while_empty_active_first_run_is_valid_test() {
  with_context("empty_desired", fn(ctx, root) {
    let active = root <> "/ytdl-sub/channels.txt"
    channel_import.read_desired_channels(active) |> should.equal(Ok([]))
    simplifile.write(active, "Keep = https://www.youtube.com/@keep\n")
    |> should.be_ok()
    simplifile.write(
      root <> "/ytdl-sub/desired-channels.txt",
      "# accidentally emptied\n",
    )
    |> should.be_ok()
    channel_import.read_desired_channels(active) |> should.be_error()
    let page =
      handlers.subscriptions(simulate.request(http.Get, "/"), ctx)
      |> simulate.read_body
    page
    |> string.contains("Your saved channels could not be loaded")
    |> should.be_true()
    page |> string.contains("active list unchanged") |> should.be_true()
    page
    |> string.contains("YouTube, ready for your Jellyfin.")
    |> should.be_false()
    simplifile.read(active)
    |> should.equal(Ok("Keep = https://www.youtube.com/@keep\n"))
  })
}

pub fn channel_form_validates_rows_labels_and_escapes_input_test() {
  handlers.channel_from_form(
    "https://www.youtube.com/@one\nhttps://www.youtube.com/@two",
    "",
  )
  |> should.be_error()
  handlers.channel_from_form(
    "https://www.youtube.com/@one",
    "Name\nOther = https://www.youtube.com/@other",
  )
  |> should.be_error()
  handlers.channel_from_form("https://www.youtube.com/@one", "Name = Other")
  |> should.be_error()
  handlers.channel_from_form("https://example.com/video", "")
  |> should.be_error()
  handlers.channel_from_form(
    "https://www.youtube.com/@one/videos",
    "My channel",
  )
  |> should.equal(
    Ok(ytdl_sub.Channel(Some("My channel"), "https://www.youtube.com/@one")),
  )
  with_context("invalid_form", fn(ctx, _) {
    let request =
      simulate.request(http.Post, "/subscriptions/channels/add")
      |> simulate.form_body([
        #("channel_url", "not a URL"),
        #("channel_label", "<script>alert(1)</script>"),
      ])
    let response = handlers.add_subscription_channel(request, ctx)
    response.status |> should.equal(400)
    let page = simulate.read_body(response)
    page |> string.contains("value=\"not a URL\"") |> should.be_true()
    page
    |> string.contains("&lt;script&gt;alert(1)&lt;/script&gt;")
    |> should.be_true()
    page |> string.contains("<script>alert(1)</script>") |> should.be_false()
  })
}

pub fn browser_add_is_additive_deduplicated_and_exports_actual_desired_list_test() {
  with_context("add_export", fn(ctx, root) {
    let active = root <> "/ytdl-sub/channels.txt"
    simplifile.write(active, "Keep = https://www.youtube.com/@keep\n")
    |> should.be_ok()
    let request =
      simulate.request(http.Post, "/subscriptions/channels/add")
      |> simulate.form_body([
        #("channel_url", "https://www.youtube.com/@added/videos"),
        #("channel_label", "Added"),
      ])
    let added = handlers.add_subscription_channel(request, ctx)
    added.status |> should.equal(303)
    added
    |> response.get_header("location")
    |> should.equal(Ok("/subscriptions?notice=channel-added"))
    let saved = channel_import.read_desired_channels(active) |> should.be_ok()
    list.length(saved) |> should.equal(2)
    // The UI reads pending desired state, not only the old active file.
    simplifile.read(active)
    |> should.equal(Ok("Keep = https://www.youtube.com/@keep\n"))
    handlers.add_subscription_channel(request, ctx)
    |> response.get_header("location")
    |> should.equal(Ok("/subscriptions?notice=already-following"))
    channel_import.read_desired_channels(active) |> should.equal(Ok(saved))
    let export =
      handlers.export_subscription_channels(
        simulate.request(http.Get, "/subscriptions/export.txt"),
        ctx,
      )
    export
    |> response.get_header("content-disposition")
    |> should.equal(Ok("attachment; filename=\"subscriptions.txt\""))
    let text = simulate.read_body(export)
    text
    |> string.contains("Keep = https://www.youtube.com/@keep")
    |> should.be_true()
    text
    |> string.contains("Added = https://www.youtube.com/@added")
    |> should.be_true()
    channel_import.parse_subscription_file(text) |> should.equal(Ok(saved))
    subscription_repo.get_config(ctx.db)
    |> should.be_ok()
    |> fn(config) { config.enabled |> should.be_false() }
  })
}

pub fn template_is_a_real_utf8_attachment_with_no_active_example_channels_test() {
  with_context("template", fn(ctx, _) {
    let download =
      handlers.subscription_file_template(
        simulate.request(http.Get, "/subscriptions/template.txt"),
        ctx,
      )
    download.status |> should.equal(200)
    download
    |> response.get_header("content-type")
    |> should.equal(Ok("text/plain; charset=utf-8"))
    download
    |> response.get_header("content-disposition")
    |> should.equal(Ok("attachment; filename=\"subscriptions.txt\""))
    let text = simulate.read_body(download)
    text |> string.contains("Name") |> should.be_false()
    text
    |> string.contains("# Example: My favourite channel =")
    |> should.be_true()
    channel_import.parse_subscription_file(text) |> should.be_error()
    Nil
  })
}

fn upload(ctx: middleware.Context, name: String, bytes: BitArray) {
  simulate.request(http.Post, "/subscriptions/channels/upload")
  |> simulate.multipart_body([], [
    #("subscription_file", simulate.FileUpload(name, "text/plain", bytes)),
  ])
  |> handlers.upload_subscription_channels(ctx)
}

fn upload_start_input(page: String) -> String {
  page
  |> string.split("<input")
  |> list.find(fn(input) {
    string.contains(input, "id=\"upload-start-downloads\"")
  })
  |> should.be_ok()
  |> string.split(">")
  |> list.first
  |> should.be_ok()
}

pub fn text_import_accepts_notepad_bom_crlf_and_preserves_saved_channels_test() {
  with_context("file_add", fn(ctx, root) {
    let active = root <> "/ytdl-sub/channels.txt"
    simplifile.write(active, "Keep = https://www.youtube.com/@keep\n")
    |> should.be_ok()
    channel_import.add_desired_channel(
      ytdl_sub.Channel(Some("Pending"), "https://www.youtube.com/@pending"),
      active,
    )
    |> should.be_ok()
    let imported =
      upload(ctx, "subscriptions.TXT", <<
        "\u{feff}# Created in Notepad\r\nNew = https://www.youtube.com/@new\r\nhttps://www.youtube.com/@KEEP/videos\r\n":utf8,
      >>)
    imported.status |> should.equal(303)
    imported
    |> response.get_header("location")
    |> should.equal(Ok("/subscriptions?notice=file-imported"))
    let saved = channel_import.read_desired_channels(active) |> should.be_ok()
    list.length(saved) |> should.equal(3)
    list.map(saved, fn(channel) { channel.label })
    |> should.equal([Some("Keep"), Some("Pending"), Some("New")])
  })
}

pub fn malformed_empty_wrong_type_and_oversized_imports_never_change_saved_list_test() {
  with_context("file_errors", fn(ctx, root) {
    let active = root <> "/ytdl-sub/channels.txt"
    let original = "Keep = https://www.youtube.com/@keep\n"
    simplifile.write(active, original) |> should.be_ok()
    channel_import.add_desired_channel(
      ytdl_sub.Channel(Some("Pending"), "https://www.youtube.com/@pending"),
      active,
    )
    |> should.be_ok()
    let before =
      simplifile.read(root <> "/ytdl-sub/desired-channels.txt")
      |> should.be_ok()
    let malformed =
      upload(ctx, "subscriptions.txt", <<
        "https://www.youtube.com/@valid\nthis is not a channel\n":utf8,
      >>)
    malformed.status |> should.equal(400)
    malformed
    |> simulate.read_body
    |> string.contains("Line 2")
    |> should.be_true()
    let error_page = simulate.read_body(malformed)
    error_page
    |> string.contains("id=\"subscription-file-option\" open")
    |> should.be_true()
    error_page
    |> string.contains(
      "aria-describedby=\"subscription-file-error subscription-file-help\" aria-invalid=\"true\"",
    )
    |> should.be_true()
    error_page
    |> upload_start_input
    |> string.contains("data-unchecked=\"true\"")
    |> should.be_true()
    error_page
    |> upload_start_input
    |> string.contains(" checked")
    |> should.be_false()
    error_page
    |> string.contains("if (uploadError && uploadInput) uploadInput.focus()")
    |> should.be_true()
    let checked_upload =
      simulate.request(http.Post, "/subscriptions/channels/upload")
      |> simulate.multipart_body([#("start_downloads", "true")], [
        #(
          "subscription_file",
          simulate.FileUpload("subscriptions.txt", "text/plain", <<
            "invalid channel":utf8,
          >>),
        ),
      ])
      |> handlers.upload_subscription_channels(ctx)
    checked_upload
    |> simulate.read_body
    |> upload_start_input
    |> string.contains(" checked")
    |> should.be_true()
    upload(ctx, "subscriptions.txt", <<"# comments only\n":utf8>>).status
    |> should.equal(400)
    upload(ctx, "subscriptions.json", <<"https://www.youtube.com/@valid":utf8>>).status
    |> should.equal(400)
    upload(ctx, "subscriptions.txt", <<255, 254, 0, 0>>).status
    |> should.equal(400)
    let oversized =
      string.repeat("a", channel_import.subscription_file_max_bytes + 1)
      |> bit_array.from_string
    upload(ctx, "subscriptions.txt", oversized).status |> should.equal(413)
    simplifile.read(active) |> should.equal(Ok(original))
    simplifile.read(root <> "/ytdl-sub/desired-channels.txt")
    |> should.equal(Ok(before))
  })
}

fn manager_status(manager: Subject(subscription_manager.SubscriptionMessage)) {
  let reply = process.new_subject()
  process.send(manager, subscription_manager.GetStatus(reply))
  process.receive(reply, 2000) |> should.be_ok()
}

fn wait_until_finished(
  manager: Subject(subscription_manager.SubscriptionMessage),
  attempts: Int,
) {
  case manager_status(manager).is_polling, attempts {
    False, _ -> Nil
    True, 0 -> should.fail()
    True, _ -> {
      process.sleep(10)
      wait_until_finished(manager, attempts - 1)
    }
  }
}

pub fn add_start_pause_and_resume_use_real_scheduler_without_resetting_preferences_test() {
  with_context("real_scheduler", fn(ctx, root) {
    let saved_config = SubscriptionConfig(False, 120, None)
    subscription_repo.update_config(ctx.db, saved_config, 1) |> should.be_ok()
    subscription_settings.save(2, 0, True) |> should.be_ok()
    let started = process.new_subject()
    let runner = fn() {
      let finish = process.new_subject()
      process.send(started, finish)
      let _ = process.receive(finish, 30_000)
      Ok(ytdl_sub.PullSummary(0, [], []))
    }
    let manager =
      subscription_manager.start_with_runner(ctx.db, runner, 30_000)
      |> should.be_ok()
    let ctx = middleware.Context(..ctx, subscription_manager: Some(manager))
    let added =
      simulate.request(http.Post, "/subscriptions/channels/add")
      |> simulate.form_body([
        #("channel_url", "https://www.youtube.com/@fixture"),
        #("start_downloads", "true"),
      ])
      |> handlers.add_subscription_channel(ctx)
    added.status |> should.equal(303)
    let finish = process.receive(started, 2000) |> should.be_ok()
    let running = manager_status(manager)
    running.enabled |> should.be_true()
    running.is_polling |> should.be_true()
    subscription_repo.get_config(ctx.db)
    |> should.be_ok()
    |> fn(config) { config.poll_interval_minutes |> should.equal(120) }
    subscription_settings.load()
    |> should.equal(subscription_settings.Settings(2, 0, True))
    handlers.pause_subscription_downloads(
      simulate.request(http.Post, "/subscriptions/pause"),
      ctx,
    ).status
    |> should.equal(303)
    let paused = manager_status(manager)
    paused.enabled |> should.be_false()
    paused.is_polling |> should.be_true()
    paused.next_poll_at |> should.equal(None)
    let fragment =
      handlers.subscriptions_live(
        simulate.request(http.Get, "/subscriptions/live"),
        ctx,
      )
      |> simulate.read_body
    fragment
    |> string.contains("Finishing the current check")
    |> should.be_true()
    fragment
    |> string.contains("action=\"/subscriptions/poll\"")
    |> should.be_false()
    handlers.poll_subscriptions(
      simulate.request(http.Post, "/subscriptions/poll"),
      ctx,
    ).status
    |> should.equal(400)
    process.receive(started, 30) |> should.be_error()
    process.send(finish, Nil)
    wait_until_finished(manager, 100)
    manager_status(manager).next_poll_at |> should.equal(None)
    handlers.start_subscription_downloads(
      simulate.request(http.Post, "/subscriptions/start"),
      ctx,
    ).status
    |> should.equal(303)
    process.receive(started, 2000) |> should.be_ok()
    manager_status(manager).is_polling |> should.be_true()
    channel_import.read_desired_channels(root <> "/ytdl-sub/channels.txt")
    |> should.be_ok()
    |> list.length
    |> should.equal(1)
    let owner = process.subject_owner(manager) |> should.be_ok()
    let monitor = process.monitor(owner)
    process.send(manager, subscription_manager.Shutdown)
    process.new_selector()
    |> process.select_specific_monitor(monitor, fn(_) { Nil })
    |> process.selector_receive(2000)
    |> should.be_ok()
  })
}

pub fn live_errors_are_visible_and_active_paused_state_is_not_called_idle_test() {
  let status = SubscriptionStatus(False, None, None, None, True)
  let body =
    jellyfin_setup.live_fragment(status, [], 0, True)
    |> element.to_document_string
  body |> string.contains("Finishing the current check") |> should.be_true()
  body |> string.contains("action=\"/subscriptions/poll\"") |> should.be_false()
  body |> string.contains("action=\"/subscriptions/start\"") |> should.be_true()
}
