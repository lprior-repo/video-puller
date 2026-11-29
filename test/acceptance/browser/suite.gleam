/// Real Edge interactions against the shipped Windows application. The external
/// downloader programs are Gleam fixtures; the runtime, SQLite, HTTP handlers,
/// scheduler, queue, browser scripts and reconciliation remain the actual app.
import acceptance/browser/page.{type Page}
import acceptance/support/runner
import acceptance/windows/common.{
  directory as mkdir, exists as is_file, read, write,
}
import acceptance/windows/native
import envoy
import gleam/bit_array
import gleam/dynamic/decode
import gleam/int
import gleam/io
import gleam/json
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/string
import infra/platform
import simplifile
import tooling/system

pub type Environment {
  Environment(
    root: String,
    state: String,
    media: String,
    library: String,
    tools: String,
    capture: String,
    url: String,
    probe: native.Probe,
    server: native.Child,
  )
}

type Job {
  Job(id: String, url: String, status: String, path: String)
}

pub fn main() {
  runner.run([
    #("first-run forms, TXT files, scheduler and navigation", fn() {
      scenario("dashboard", first_run)
    }),
    #("settings, downloads, queue, history, retry and invalid forms", fn() {
      scenario("other-pages", other_pages)
    }),
  ])
}

fn scenario(name: String, run: fn(Environment, Page) -> Nil) -> Nil {
  page.assert_that(
    platform.is_windows(),
    "Browser acceptance requires the real Windows package and Edge",
  )
  let assert Ok(root) = system.temp_directory("VP browser acceptance ")
  let probe = native.start_probe()
  system.protect(
    fn() {
      let env = start_environment(root, probe)
      system.protect(
        fn() {
          await_health(env)
          let browser =
            page.open(
              env.url,
              platform.absolute_path(
                "test/acceptance/browser/driver/bridge.mjs",
              ),
            )
          system.protect(
            fn() {
              case system.attempt(fn() { run(env, browser) }) {
                Ok(_) -> Nil
                Error(message) -> {
                  let _ =
                    system.attempt(fn() {
                      page.screenshot(
                        browser,
                        env.capture <> "/" <> name <> "-failure.png",
                      )
                    })
                  let #(out, err) = native.output(probe, env.server)
                  io.println(string.slice(out <> err, -12_000, 12_000))
                  panic as message
                }
              }
            },
            fn() { page.close(browser) },
          )
        },
        fn() { stop_environment(env, name) },
      )
    },
    fn() {
      native.stop_probe(probe)
      let _ = system.remove_tree(root)
      Nil
    },
  )
}

fn start_environment(root: String, probe: native.Probe) -> Environment {
  let assert Ok(package) = envoy.get("VIDEO_PULLER_WINDOWS_PACKAGE")
  let assert Ok(probe_executable) = envoy.get("VP_ACCEPTANCE_NATIVE_PROBE")
  let assert Ok(beam_paths) = envoy.get("VP_ACCEPTANCE_BEAM_PATHS")
  let assert Ok(windows) = envoy.get("WINDIR")
  let assert Ok(path) = envoy.get("PATH")
  let state = platform.join(root, "Private state Québec 漢字")
  let media = platform.join(root, "Videos Québec")
  let library = platform.join(media, "library")
  let tools = platform.join(root, "Fixture tools")
  let capture =
    envoy.get("VIDEO_PULLER_UI_CAPTURE_DIR")
    |> result.unwrap(platform.join(root, "screenshots"))
  list.each([platform.join(state, "ytdl-sub"), library, tools, capture], mkdir)
  let template = platform.join(state, "ytdl-sub/channels.txt")
  write(template, "# Empty first-run list\n")
  list.each(["yt-dlp.exe", "ytdl-sub.exe"], fn(name) {
    let assert Ok(_) =
      simplifile.copy_file(probe_executable, platform.join(tools, name))
    Nil
  })
  let port = system.free_port()
  let url = "http://127.0.0.1:" <> int.to_string(port)
  let helper = platform.join(package, "tools/vp-process.exe")
  let clear = [
    "STORAGE_VOLUME", "STORAGE_VOLUME_UUID", "STORAGE_CHECK_PATH",
    "STATE_BACKUP_DIR", "JELLYFIN_API_KEY", "JELLYFIN_API_KEY_FILE",
    "JELLYFIN_LIBRARY_ID", "JELLYFIN_USER_ID", "YOUTUBE_COOKIE_FILE",
    "YOUTUBE_SESSION_BROWSER", "ERL_FLAGS", "ERL_AFLAGS", "ERL_ZFLAGS",
    "ERL_LIBS", "ERL_ROOTDIR",
  ]
  let environment = [
    #(
      "PATH",
      string.join(
        [
          tools,
          platform.join(package, "runtime/bin"),
          platform.join(package, "tools"),
          path,
        ],
        ";",
      ),
    ),
    #("DATA_DIR", state),
    #("DB_PATH", platform.join(state, "video_eater.db")),
    #("LIBRARY_DIR", library),
    #("OUTPUT_DIR", platform.join(media, "downloads")),
    #("WORK_DIR", platform.join(media, ".working")),
    #("CHANNELS_TEMPLATE", template),
    #("STATIC_DIR", platform.join(package, "shipment/video_puller/priv/static")),
    #("MEDIA_SERVER", "jellyfin"),
    #("HOST", "127.0.0.1"),
    #("PORT", int.to_string(port)),
    #("MIN_FREE_GB", "1"),
    #("SUBSCRIPTION_WORKERS", "1"),
    #("SUBSCRIPTION_DAYS", "0"),
    #("SUBSCRIPTION_BACKFILL", "false"),
    #("JELLYFIN_DELETE_WATCHED", "false"),
    #("JELLYFIN_URL", "http://127.0.0.1:8096"),
    #("MAX_CONCURRENCY", "1"),
    #("SECRET_KEY", "browser-acceptance-only-not-a-real-secret-key"),
    #("VIDEO_PULLER_PROCESS_HELPER", helper),
    #("VP_UI_FIXTURE_DIR", tools),
    #("POLL_INTERVAL_MS", "1000"),
    #("VP_ACCEPTANCE_FIXTURE_MODULE", "acceptance@browser@download_fixture"),
    #("VP_ACCEPTANCE_ERL", platform.join(package, "runtime/bin/erl.exe")),
    #("VP_ACCEPTANCE_BEAM_PATHS", beam_paths),
  ]
  let shell =
    platform.join(windows, "System32/WindowsPowerShell/v1.0/powershell.exe")
  let arguments = [
    "run",
    "--owner",
    int.to_string(native.pid(probe)),
    "--state",
    platform.join(root, "owned-server"),
    "--quiet-ready",
    "--",
    shell,
    "-NoLogo",
    "-NoProfile",
    "-NonInteractive",
    "-ExecutionPolicy",
    "Bypass",
    "-File",
    platform.join(package, "shipment-host.ps1"),
    "-Entrypoint",
    platform.join(package, "shipment/entrypoint.ps1"),
  ]
  let server =
    native.start_with_unset(
      probe,
      helper,
      ["--stdin-argv"],
      state,
      environment,
      clear,
    )
  native.write(probe, server, argument_frame(arguments))
  Environment(root, state, media, library, tools, capture, url, probe, server)
}

fn argument_frame(arguments: List(String)) -> BitArray {
  let fields =
    list.map(arguments, fn(value) {
      let bytes = bit_array.from_string(value)
      <<bit_array.byte_size(bytes):little-size(32), bytes:bits>>
    })
    |> bit_array.concat
  let payload = <<list.length(arguments):little-size(32), fields:bits>>
  <<"VPA1":utf8, bit_array.byte_size(payload):little-size(32), payload:bits>>
}

fn await_health(env: Environment) -> Nil {
  page.eventually(60_000, "packaged application health", fn() {
    case native.poll(env.probe, env.server) {
      Some(_) -> {
        let #(out, err) = native.output(env.probe, env.server)
        panic as { "Application exited: " <> out <> err }
      }
      None -> common.health(env.url)
    }
  })
}

fn stop_environment(env: Environment, name: String) -> Nil {
  case native.poll(env.probe, env.server) {
    None -> {
      native.close_input(env.probe, env.server)
      case
        system.attempt(fn() {
          let _ = native.wait(env.probe, env.server, 30_000)
          Nil
        })
      {
        Ok(_) -> Nil
        Error(_) -> {
          native.kill(env.probe, env.server)
          let _ = native.wait(env.probe, env.server, 10_000)
          Nil
        }
      }
    }
    Some(_) -> Nil
  }
  let #(out, err) = native.output(env.probe, env.server)
  write(env.capture <> "/" <> name <> "-server.log", out <> err)
  native.release(env.probe, env.server)
}

fn shot(env: Environment, browser: Page, name: String) -> Nil {
  page.screenshot(browser, env.capture <> "/" <> name <> ".png")
}

fn same_path(env: Environment, actual: String, expected: String) -> Nil {
  page.equal(
    native.canonical_path(env.probe, actual),
    native.canonical_path(env.probe, expected),
    "Expected the same physical path",
  )
}

fn health_enabled(env: Environment, browser: Page) -> Bool {
  let assert Ok(value) =
    page.get(browser, env.url <> "/health").text
    |> json.parse(decode.at(["auto_download_enabled"], decode.bool))
  value
}

fn exported(env: Environment, browser: Page) -> String {
  page.get(browser, env.url <> "/subscriptions/export.txt").text
}

fn mobile(env: Environment, browser: Page, name: String) -> Nil {
  page.viewport(browser, 390, 844)
  shot(env, browser, name <> "-mobile")
  let width =
    page.evaluate(browser, "document.documentElement.scrollWidth", decode.int)
  page.assert_that(width <= 391, name <> " overflows a 390px viewport")
  page.viewport(browser, 1440, 1080)
}

fn jobs(env: Environment) -> List(Job) {
  let decoder = {
    use id <- decode.field(0, decode.string)
    use url <- decode.field(1, decode.string)
    use status <- decode.field(2, decode.string)
    use path <- decode.field(3, decode.optional(decode.string))
    decode.success(Job(id, url, status, option.unwrap(path, "")))
  }
  common.query(
    platform.join(env.state, "video_eater.db"),
    "SELECT id, url, status, path FROM video_jobs ORDER BY created_at, id",
    decoder,
  )
}

fn wait_job(env: Environment, url: String, status: String) -> Job {
  let matching = fn() {
    list.filter(jobs(env), fn(job) { job.url == url && job.status == status })
  }
  page.eventually(40_000, url <> " to reach " <> status, fn() {
    !list.is_empty(matching())
  })
  let assert Ok(job) = list.last(matching())
  job
}

fn first_run(env: Environment, browser: Page) -> Nil {
  page.equal(
    page.goto(browser, env.url <> "/"),
    200,
    "First-run dashboard HTTP response",
  )
  page.equal(
    page.title(browser),
    "Video Puller - Your library",
    "First-run title",
  )
  page.visible(browser, page.role("button", "Add & start downloads"))
  page.enabled(
    browser,
    page.role("button", "Add a channel to start"),
    False,
    15_000,
  )
  page.click(browser, page.role("button", "Copy path"))
  page.visible(browser, page.role("button", "Copied"))
  same_path(
    env,
    page.evaluate(browser, "navigator.clipboard.readText()", decode.string),
    env.library,
  )
  shot(env, browser, "dashboard-first-run")

  page.click(browser, page.css(".setup-file-option > summary"))
  let #(name, starter) =
    page.download(browser, page.role("link", "Create subscriptions.txt"))
  page.equal(name, "subscriptions.txt", "Starter filename")
  page.assert_that(
    list.all(string.split(starter, "\n"), fn(line) {
      string.trim(line) == "" || string.starts_with(line, "#")
    }),
    "Starter list must contain comments only",
  )

  page.fill(
    browser,
    page.label("YouTube URL"),
    "https://example.com/not-youtube",
  )
  page.check(browser, page.css("#start-downloads"), False)
  page.click(browser, page.role("button", "Add channel"))
  page.visible(browser, page.role("alert", ""))
  page.value(
    browser,
    page.label("YouTube URL"),
    "https://example.com/not-youtube",
  )
  shot(env, browser, "dashboard-validation")

  page.fill(
    browser,
    page.label("YouTube URL"),
    "https://www.youtube.com/@FirstQA",
  )
  page.click(browser, page.css(".setup-name-option > summary"))
  page.fill(browser, page.label("Display name"), "First Québec channel")
  page.check(browser, page.css("#start-downloads"), False)
  page.click(browser, page.role("button", "Add channel"))
  page.visible(browser, page.text("Channel saved"))
  page.equal(
    health_enabled(env, browser),
    False,
    "Saving a channel must preserve paused downloads",
  )
  let before = exported(env, browser)
  page.assert_that(
    string.contains(
      before,
      "First Québec channel = https://www.youtube.com/@FirstQA",
    ),
    "Export must contain the actual saved Unicode channel",
  )

  page.click(browser, page.css(".setup-file-option > summary"))
  page.upload(
    browser,
    page.css("#subscription-file"),
    bit_array.from_string(
      "New = https://www.youtube.com/@NotImportedQA\nnot a URL\n",
    ),
  )
  page.check(
    browser,
    page.label("Start automatic downloads after importing"),
    False,
  )
  page.click(browser, page.role("button", "Import subscriptions.txt"))
  assert_import_error(env, browser, "Line 2", before)
  list.each(
    [
      #(
        <<255, 254, 78, 0, 111, 0, 116, 0, 101, 0, 112, 0, 97, 0, 100, 0>>,
        "UTF-8",
      ),
      #(
        bit_array.from_string("#" <> string.repeat("x", 262_144)),
        "smaller than 256 KiB",
      ),
    ],
    fn(test_case) {
      page.upload(browser, page.css("#subscription-file"), test_case.0)
      page.click(browser, page.role("button", "Import subscriptions.txt"))
      assert_import_error(env, browser, test_case.1, before)
    },
  )
  page.upload(
    browser,
    page.css("#subscription-file"),
    bit_array.from_string(
      "\u{feff}# Notepad UTF-8 with BOM\r\nSecond = https://www.youtube.com/@SecondQA\r\nRenamed duplicate = https://www.youtube.com/@FirstQA\r\n",
    ),
  )
  page.check(
    browser,
    page.label("Start automatic downloads after importing"),
    False,
  )
  page.click(browser, page.role("button", "Import subscriptions.txt"))
  page.visible(browser, page.text("Subscriptions imported"))
  let current = exported(env, browser)
  page.assert_that(
    string.contains(current, "First Québec channel ="),
    "Import must preserve existing channel label",
  )
  page.assert_that(
    string.contains(current, "Second ="),
    "Import must append the new channel",
  )
  page.equal(
    list.length(string.split(current, "https://")) - 1,
    2,
    "Import must deduplicate channel URLs",
  )
  page.click(browser, page.css(".setup-file-option > summary"))
  let #(_, downloaded) =
    page.download(browser, page.role("link", "Download my current list"))
  page.equal(
    downloaded,
    current,
    "Current-list download must match actual export",
  )
  shot(env, browser, "dashboard-saved-subscriptions")

  page.equal(
    page.request(
      browser,
      "POST",
      env.url <> "/subscriptions/settings",
      [
        #("poll_interval_minutes", "93"),
        #("workers", "1"),
        #("days", "0"),
        #("skip_restricted", "true"),
      ],
      [#("Origin", env.url)],
    ).status,
    200,
    "Save custom interval",
  )
  let _ = page.goto(browser, env.url <> "/subscriptions")
  page.click(browser, page.css(".setup-advanced > summary"))
  page.value(
    browser,
    page.css(
      "form[action='/subscriptions/settings'] [name='poll_interval_minutes']",
    ),
    "93",
  )
  page.click(
    browser,
    page.css("form[action='/subscriptions/settings'] button[type='submit']"),
  )
  page.visible(browser, page.text("Settings saved"))
  page.click(browser, page.css(".setup-advanced > summary"))
  page.value(browser, page.css("[name='poll_interval_minutes']"), "93")
  page.value(browser, page.css("[name='days']"), "0")
  shot(env, browser, "subscription-settings")

  let sample = env.library <> "/First Québec channel/Season 2026/acceptance.mp4"
  mkdir(platform.dirname(sample))
  write(sample, "Offline reconciliation fixture, not a network download.")
  write(
    string.replace(sample, ".mp4", ".info.json"),
    json.to_string(
      json.object([
        #("id", json.string("AbcDef12345")),
        #("title", json.string("Offline acceptance video")),
        #("channel", json.string("First Québec channel")),
        #("channel_id", json.string("UC" <> string.repeat("A", 22))),
        #("upload_date", json.string("20261129")),
        #("duration", json.int(83)),
        #(
          "webpage_url",
          json.string("https://www.youtube.com/watch?v=AbcDef12345"),
        ),
        #(
          "description",
          json.string(
            "A saved video recovered by the real library reconciler. Unicode: Québec / 漢字.",
          ),
        ),
        #("view_count", json.int(1234)),
      ]),
    ),
  )
  page.click(browser, page.role("button", "Start automatic downloads"))
  page.contains(
    browser,
    page.css("#subscription-live"),
    "Checking channels",
    20_000,
  )
  page.click(browser, page.role("button", "Pause automatic checks"))
  page.contains(
    browser,
    page.css("#subscription-live"),
    "future checks paused",
    10_000,
  )
  page.contains(
    browser,
    page.css("#subscription-live"),
    "Automatic downloads are paused",
    30_000,
  )
  page.equal(
    health_enabled(env, browser),
    False,
    "Pause must disable the actual scheduler",
  )
  page.contains(
    browser,
    page.css(".feed-title"),
    "Offline acceptance video",
    15_000,
  )
  page.text_is(browser, page.css(".feed-status"), "Downloaded")
  page.click(browser, page.css(".feed-description > summary"))
  page.contains(
    browser,
    page.css(".feed-description"),
    "real library reconciler",
    15_000,
  )
  page.equal(
    page.attribute(browser, page.css(".feed-source-link"), "href"),
    "https://www.youtube.com/watch?v=AbcDef12345",
    "Original video link",
  )
  shot(env, browser, "library-populated")
  page.click(browser, page.role("button", "Start automatic downloads"))
  page.enabled(browser, page.role("button", "Check now"), True, 30_000)
  write(env.tools <> "/fail-subscriptions", "Deliberate offline failure")
  page.click(browser, page.role("button", "Check now"))
  page.visible(browser, page.text("Channel check requested"))
  page.click(browser, page.role("button", "Pause automatic checks"))
  page.contains(
    browser,
    page.css("#subscription-live"),
    "Automatic downloads are paused",
    30_000,
  )
  page.visible(browser, page.css(".setup-check-errors"))
  page.click(browser, page.css(".setup-check-errors > summary"))
  page.contains(
    browser,
    page.css(".setup-check-errors"),
    "Offline acceptance fixture failure",
    15_000,
  )
  page.contains(
    browser,
    page.css(".feed-title"),
    "Offline acceptance video",
    15_000,
  )
  page.assert_that(
    is_file(sample),
    "A failed check must preserve existing media",
  )
  shot(env, browser, "library-check-error")
  list.each(
    [
      "Download a video",
      "Download queue",
      "History",
      "Advanced settings",
      "Your library",
    ],
    fn(name) {
      page.equal(
        page.navigate(
          browser,
          page.within(page.css("nav"), page.role("link", name)),
        ),
        200,
        name <> " navigation response",
      )
      page.assert_that(
        string.starts_with(page.title(browser), "Video Puller - "),
        name <> " page title",
      )
    },
  )
  page.viewport(browser, 390, 844)
  let _ = page.goto(browser, env.url <> "/")
  page.assert_that(
    page.evaluate(browser, "document.documentElement.scrollWidth", decode.int)
      <= 391,
    "Dashboard must fit a 390px viewport",
  )
  shot(env, browser, "dashboard-mobile")
  page.equal(page.errors(browser), [], "Browser JavaScript errors")
  common.check_database(platform.join(env.state, "video_eater.db"))
}

fn assert_import_error(
  env: Environment,
  browser: Page,
  expected: String,
  before: String,
) -> Nil {
  page.contains(browser, page.role("alert", ""), expected, 15_000)
  page.visible(browser, page.css("#subscription-file"))
  page.equal(
    page.evaluate(browser, "document.activeElement.id", decode.string),
    "subscription-file",
    "Failed import must focus the upload control",
  )
  page.equal(
    exported(env, browser),
    before,
    "Invalid import must leave the saved subscriptions unchanged",
  )
}

fn other_pages(env: Environment, browser: Page) -> Nil {
  let _ = page.goto(browser, env.url <> "/settings")
  let output = platform.join(env.media, "Other-site downloads Québec")
  mkdir(output)
  list.each(
    [
      #("Output Directory", output),
      #("Format Selection", "best[height<=720]"),
      #("Max File Size", "750M"),
    ],
    fn(field) { page.fill(browser, page.label(field.0), field.1) },
  )
  page.click(browser, page.text("Audio Only Mode"))
  page.checked(browser, page.css("#audio_only"), True)
  page.select(browser, page.label("Audio Format"), "opus")
  page.click(browser, page.text("Allow Playlists"))
  page.checked(browser, page.css("#allow_playlist"), True)
  case page.state(browser, page.css("#use_channel_folders")).checked {
    True -> page.click(browser, page.text("Organize by Channel"))
    False -> Nil
  }
  list.each(
    [
      #("Download Timeout", "11"),
      #("Rate Limit Delay", "750"),
      #("Bandwidth Limit", "2M"),
    ],
    fn(field) { page.fill(browser, page.label(field.0), field.1) },
  )
  page.click(browser, page.role("button", "Save Settings"))
  page.contains(browser, page.role("status", ""), "saved", 15_000)
  page.reload(browser)
  same_path(
    env,
    page.state(browser, page.css("#output_directory")).value,
    output,
  )
  list.each(
    [
      #("#format", "best[height<=720]"),
      #("#max_filesize", "750M"),
      #("#audio_format", "opus"),
      #("#download_timeout_minutes", "11"),
      #("#rate_limit_delay_ms", "750"),
      #("#bandwidth_limit", "2M"),
    ],
    fn(field) { page.value(browser, page.css(field.0), field.1) },
  )
  page.checked(browser, page.css("#audio_only"), True)
  page.checked(browser, page.css("#allow_playlist"), True)
  page.checked(browser, page.css("#use_channel_folders"), False)
  shot(env, browser, "settings-saved")
  mobile(env, browser, "settings")

  page.fill(browser, page.css("#max_filesize"), "not-a-size")
  page.click(browser, page.role("button", "Save Settings"))
  page.visible(browser, page.role("alert", ""))
  page.value(browser, page.css("#max_filesize"), "not-a-size")
  same_path(
    env,
    page.state(browser, page.css("#output_directory")).value,
    output,
  )
  shot(env, browser, "settings-validation")
  let _ = page.goto(browser, env.url <> "/settings")
  page.value(browser, page.css("#max_filesize"), "750M")

  let _ = page.goto(browser, env.url <> "/download")
  same_path(
    env,
    string.trim(
      page.state(browser, page.css(".download-dir-banner .path")).text,
    ),
    output,
  )
  page.count(browser, page.css("form[action='/jobs'] [name='quality']"), 0)
  page.assert_that(
    tab_to_url(browser, 16),
    "The video URL field must be reachable with Tab",
  )
  page.type_text(browser, "ftp://example.com/unsupported")
  page.click(browser, page.css("form[action='/jobs'] button[type='submit']"))
  page.visible(browser, page.role("alert", ""))
  page.value(
    browser,
    page.css("form[action='/jobs'] input[name='url']"),
    "ftp://example.com/unsupported",
  )
  page.equal(jobs(env), [], "Invalid single URL must create no jobs")
  page.click(
    browser,
    page.css("details:has(form[action='/jobs/batch']) > summary"),
  )
  let bad_batch = "https://example.com/must-not-be-queued\nnot a URL"
  page.fill(
    browser,
    page.css("form[action='/jobs/batch'] textarea[name='urls']"),
    bad_batch,
  )
  page.click(
    browser,
    page.css("form[action='/jobs/batch'] button[type='submit']"),
  )
  page.visible(browser, page.role("alert", ""))
  page.value(
    browser,
    page.css("form[action='/jobs/batch'] textarea[name='urls']"),
    bad_batch,
  )
  page.visible(
    browser,
    page.css("form[action='/jobs/batch'] textarea[name='urls']"),
  )
  page.equal(jobs(env), [], "A mixed-validity batch must create no jobs")
  shot(env, browser, "download-validation")

  let success_url = "https://example.com/slow-success"
  page.fill(
    browser,
    page.css("form[action='/jobs'] input[name='url']"),
    success_url,
  )
  page.click(browser, page.css("form[action='/jobs'] button[type='submit']"))
  page.url_is(browser, env.url <> "/queue")
  page.contains(browser, page.css(".status-badge"), "Downloading", 20_000)
  shot(env, browser, "queue-active")
  mobile(env, browser, "queue-active")
  page.expect(
    browser,
    page.text("Queue is empty"),
    30_000,
    "Queue completes through automatic refresh",
    fn(state) { state.count == 1 && state.visible },
  )
  let completed = wait_job(env, success_url, "completed")
  page.assert_that(
    is_file(completed.path),
    "Completed job must point to a real output file",
  )
  let actual_path =
    native.canonical_path(env.probe, completed.path)
    |> platform.normalize_path
    |> string.lowercase
  let parent_path =
    native.canonical_path(env.probe, output)
    |> platform.normalize_path
    |> string.lowercase
  page.assert_that(
    string.starts_with(actual_path, parent_path <> "/"),
    "Completed output must remain under the saved destination",
  )
  let arguments =
    read(env.tools <> "/slow-success.args")
    |> string.split("\n")
    |> list.map(string.trim_end)
  page.assert_that(
    list.contains(arguments, "--extract-audio"),
    "Worker must apply audio extraction",
  )
  page.equal(
    option_value(arguments, "--audio-format"),
    "opus",
    "Worker audio format",
  )
  page.equal(
    option_value(arguments, "--max-filesize"),
    "750M",
    "Worker file size limit",
  )
  page.equal(
    option_value(arguments, "--limit-rate"),
    "2M",
    "Worker bandwidth limit",
  )
  page.assert_that(
    list.contains(arguments, "--yes-playlist"),
    "Worker playlist option",
  )
  page.assert_that(
    !string.contains(option_value(arguments, "--output"), "%(channel)s/"),
    "Worker must apply the disabled channel-subfolder setting",
  )

  let _ = page.goto(browser, env.url <> "/download")
  let retry_url = "https://example.com/retry-once"
  page.fill(
    browser,
    page.css("form[action='/jobs'] input[name='url']"),
    retry_url,
  )
  page.click(browser, page.css("form[action='/jobs'] button[type='submit']"))
  let _ = wait_job(env, retry_url, "failed")
  let _ = page.goto(browser, env.url <> "/history")
  page.count(browser, page.css(".status-badge"), 2)
  page.click(browser, page.role("link", "Completed"))
  page.count(browser, page.css(".status-badge"), 1)
  page.text_is(browser, page.css(".status-badge"), "Completed")
  page.visible(browser, page.role("button", "Show in Folder"))
  mobile(env, browser, "history-completed")
  page.equal(
    page.navigate(browser, page.role("button", "Show in Folder")),
    200,
    "Show in Folder must return promptly after the native action",
  )
  page.click(browser, page.role("link", "Failed"))
  page.count(browser, page.css(".status-badge"), 1)
  page.text_is(browser, page.css(".status-badge"), "Failed")
  page.visible(
    browser,
    page.containing_text(
      "Download failed with exit code 1: Deliberate offline fixture failure for the Retry UI.",
    ),
  )
  shot(env, browser, "history-failed")
  page.click(browser, page.role("button", "Retry"))
  page.url_is(browser, env.url <> "/queue")
  let _ = wait_job(env, retry_url, "completed")
  let _ = page.goto(browser, env.url <> "/history?filter=completed")
  page.count(browser, page.css(".status-badge"), 2)
  page.click(browser, page.role("link", "All"))
  page.count(browser, page.css(".status-badge"), 3)

  let _ = page.goto(browser, env.url <> "/download")
  page.click(
    browser,
    page.css("details:has(form[action='/jobs/batch']) > summary"),
  )
  page.fill(
    browser,
    page.css("form[action='/jobs/batch'] textarea[name='urls']"),
    "https://example.com/batch-one\nhttps://example.com/batch-two",
  )
  page.click(
    browser,
    page.css("form[action='/jobs/batch'] button[type='submit']"),
  )
  page.url_is(browser, env.url <> "/queue")
  let _ = wait_job(env, "https://example.com/batch-one", "completed")
  let _ = wait_job(env, "https://example.com/batch-two", "completed")
  let _ = page.goto(browser, env.url <> "/download")
  page.equal(
    page.navigate(browser, page.role("button", "Open Folder")),
    200,
    "Open Folder must return promptly after the native action",
  )

  let job_count = list.length(jobs(env))
  let _ = page.goto(browser, env.url <> "/download")
  page.fill(
    browser,
    page.css("form[action='/jobs'] input[name='url']"),
    "https://www.youtube.com/watch?v=AbcDef12345",
  )
  page.check(
    browser,
    page.css("form[action='/jobs'] input[name='start_downloads']"),
    False,
  )
  page.click(browser, page.css("form[action='/jobs'] button[type='submit']"))
  page.eventually(15_000, "YouTube request routes to subscriptions", fn() {
    string.starts_with(page.url(browser), env.url <> "/subscriptions")
  })
  page.assert_that(
    string.contains(exported(env, browser), "AbcDef12345"),
    "Manual YouTube request must use the existing saved list",
  )
  page.equal(
    health_enabled(env, browser),
    False,
    "Unchecked start must preserve paused scheduling",
  )
  page.equal(
    list.length(jobs(env)),
    job_count,
    "YouTube request must not create a competing worker job",
  )
  let _ = page.goto(browser, env.url <> "/download")
  page.fill(
    browser,
    page.css("form[action='/jobs'] input[name='url']"),
    "https://www.youtube.com/watch?v=ZyxWvu98765",
  )
  page.check(
    browser,
    page.css("form[action='/jobs'] input[name='start_downloads']"),
    True,
  )
  page.click(browser, page.css("form[action='/jobs'] button[type='submit']"))
  page.contains(
    browser,
    page.css("#subscription-live"),
    "Checking channels",
    20_000,
  )
  page.click(browser, page.role("button", "Pause automatic checks"))
  page.equal(
    list.length(jobs(env)),
    job_count,
    "Checked YouTube start must still use the subscription engine",
  )
  let _ = page.goto(browser, env.url <> "/download")
  shot(env, browser, "download-page")
  mobile(env, browser, "download")
  page.equal(page.errors(browser), [], "Browser JavaScript errors")
}

fn tab_to_url(browser: Page, remaining: Int) -> Bool {
  case remaining <= 0 {
    True -> False
    False -> {
      page.press(browser, "Tab")
      case
        page.evaluate(
          browser,
          "document.activeElement.matches('form[action=\"/jobs\"] input[name=\"url\"]')",
          decode.bool,
        )
      {
        True -> True
        False -> tab_to_url(browser, remaining - 1)
      }
    }
  }
}

fn option_value(arguments: List(String), flag: String) -> String {
  case arguments {
    [name, value, ..] if name == flag -> value
    [_, ..rest] -> option_value(rest, flag)
    [] -> panic as { "Worker argument missing: " <> flag }
  }
}
