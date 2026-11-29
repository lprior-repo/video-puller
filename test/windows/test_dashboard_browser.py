"""Exercise the shipped dashboard in Edge against the real Windows application.

Only the two download commands are controlled fixtures. The bundled BEAM runtime,
SQLite, HTTP handlers, scheduler, worker queue, forms and browser scripts are real;
no request is sent to YouTube. Fixture files exercise reconciliation and completion,
not media playback. Screenshots retain normal, error, populated and mobile views.
"""
from contextlib import closing
import json
import os
from pathlib import Path
import re
import socket
import sqlite3
import struct
import subprocess
import sys
import tempfile
import time
import unittest
import urllib.request


def argument_frame(arguments):
    fields = [argument.encode("utf-8") for argument in arguments]
    payload = struct.pack("<I", len(fields))
    payload += b"".join(struct.pack("<I", len(field)) + field for field in fields)
    return b"VPA1" + struct.pack("<I", len(payload)) + payload


@unittest.skipUnless(os.name == "nt" and os.environ.get("VIDEO_PULLER_WINDOWS_PACKAGE"),
                     "Requires the real Windows package and installed Edge")
class DashboardBrowserTest(unittest.TestCase):
    def report_server_log(self):
        # Windows runners can use cp1252 stdout. Keep a failure's original
        # traceback even when the application log contains Unicode paths.
        log = (self.root / "server.log").read_text(encoding="utf-8", errors="replace")[-12000:]
        encoding = sys.stdout.encoding or "utf-8"
        print(log.encode(encoding, errors="backslashreplace").decode(encoding))

    def setUp(self):
        self.package = Path(os.environ["VIDEO_PULLER_WINDOWS_PACKAGE"]).resolve()
        self.temporary = tempfile.TemporaryDirectory(prefix="VP browser acceptance ")
        self.root = Path(self.temporary.name)
        self.state = self.root / "Private state Qu\u00e9bec \u6f22\u5b57"
        self.media = self.root / "Videos Qu\u00e9bec"
        self.library = self.media / "library"
        self.tools = self.root / "Fixture tools"
        for directory in (self.state / "ytdl-sub", self.library, self.tools):
            directory.mkdir(parents=True)
        self.capture = Path(os.environ.get("VIDEO_PULLER_UI_CAPTURE_DIR", self.root / "screenshots"))
        self.capture.mkdir(parents=True, exist_ok=True)
        self.template = self.state / "ytdl-sub/channels.txt"
        self.template.write_text("# Empty first-run list\n", encoding="utf-8")
        source = self.tools / "DownloadFixture.cs"
        source.write_text(r'''
using System;
using System.IO;
using System.Reflection;
using System.Security.Cryptography;
using System.Text;
using System.Threading;
class DownloadFixture {
    static int Main(string[] args) {
        Console.OutputEncoding = new UTF8Encoding(false);
        if (Path.GetFileNameWithoutExtension(Assembly.GetExecutingAssembly().Location) == "yt-dlp") {
            if (Array.IndexOf(args, "--version") >= 0) Console.WriteLine("browser-acceptance-fixture");
            else if (Array.IndexOf(args, "--output") >= 0) {
                // The worker, persistence and progress parsing are real. Only
                // the external downloader is an offline, deterministic fixture.
                string url = args[args.Length - 1];
                Uri address = new Uri(url);
                if (address.Host != "example.com") return 9;
                string slug = address.AbsolutePath.Trim('/').Replace('/', '-');
                string fixtures = Environment.GetEnvironmentVariable("VP_UI_FIXTURE_DIR");
                File.WriteAllLines(Path.Combine(fixtures, slug + ".args"), args, new UTF8Encoding(false));
                string failedOnce = Path.Combine(fixtures, slug + ".attempted");
                if (slug == "retry-once" && !File.Exists(failedOnce)) {
                    File.WriteAllText(failedOnce, "first attempt");
                    Console.Error.WriteLine("Deliberate offline fixture failure for the Retry UI.");
                    return 1;
                }
                Console.WriteLine("[download] 25.0% of 100.0MiB at 1.0MiB/s ETA 00:10");
                Thread.Sleep(slug.Contains("slow") ? 10000 : 300);
                string output = args[Array.IndexOf(args, "--output") + 1]
                    .Replace("%(channel)s", "Acceptance")
                    .Replace("%(title)s", slug)
                    .Replace("%(upload_date>%Y-%m-%d)s", "2026-11-29")
                    .Replace("%(ext)s", "mp4");
                Directory.CreateDirectory(Path.GetDirectoryName(output));
                File.WriteAllText(output, "Offline UI acceptance fixture; not downloaded media.");
                Console.WriteLine("[download] 100.0% of 100.0MiB at 1.0MiB/s ETA 00:00");
                Console.WriteLine(output);
            }
            else {
                using (SHA256 hash = SHA256.Create())
                    Console.WriteLine("UC" + BitConverter.ToString(hash.ComputeHash(Encoding.UTF8.GetBytes(args[args.Length - 1]))).Replace("-", "").Substring(0, 22));
                Console.WriteLine("Acceptance channel");
            }
        } else {
            Console.WriteLine("Local browser acceptance fixture; no network access.");
            Thread.Sleep(3000);
            if (File.Exists(Path.Combine(Environment.GetEnvironmentVariable("VP_UI_FIXTURE_DIR"), "fail-subscriptions"))) {
                Console.Error.WriteLine("ERROR: Offline acceptance fixture failure. The saved media must remain available.");
                return 1;
            }
            Console.WriteLine("No new videos to download.");
        }
        return 0;
    }
}
''', encoding="utf-8")
        compiler = Path(os.environ["WINDIR"]) / "Microsoft.NET/Framework64/v4.0.30319/csc.exe"
        for name in ("yt-dlp.exe", "ytdl-sub.exe"):
            subprocess.run([str(compiler), "/nologo", "/target:exe", "/platform:x64",
                            "/out:" + str(self.tools / name), str(source)], check=True,
                           capture_output=True, timeout=45)
        with socket.socket() as listener:
            listener.bind(("127.0.0.1", 0))
            self.port = listener.getsockname()[1]
        self.url = f"http://127.0.0.1:{self.port}"
        environment = dict(os.environ)
        for name in ("STORAGE_VOLUME", "STORAGE_VOLUME_UUID", "STORAGE_CHECK_PATH", "STATE_BACKUP_DIR",
                     "JELLYFIN_API_KEY", "JELLYFIN_API_KEY_FILE", "JELLYFIN_LIBRARY_ID",
                     "JELLYFIN_USER_ID", "YOUTUBE_COOKIE_FILE", "YOUTUBE_SESSION_BROWSER",
                     "ERL_FLAGS", "ERL_AFLAGS", "ERL_ZFLAGS", "ERL_LIBS", "ERL_ROOTDIR"):
            environment.pop(name, None)
        environment.update(
            PATH=os.pathsep.join((str(self.tools), str(self.package / "runtime/bin"),
                                  str(self.package / "tools"), environment["PATH"])),
            DATA_DIR=str(self.state), DB_PATH=str(self.state / "video_eater.db"),
            LIBRARY_DIR=str(self.library), OUTPUT_DIR=str(self.media / "downloads"),
            WORK_DIR=str(self.media / ".working"), CHANNELS_TEMPLATE=str(self.template),
            STATIC_DIR=str(self.package / "shipment/video_puller/priv/static"),
            MEDIA_SERVER="jellyfin", HOST="127.0.0.1", PORT=str(self.port),
            MIN_FREE_GB="1", SUBSCRIPTION_WORKERS="1", SUBSCRIPTION_DAYS="0",
            SUBSCRIPTION_BACKFILL="false", JELLYFIN_DELETE_WATCHED="false",
            JELLYFIN_URL="http://127.0.0.1:8096", MAX_CONCURRENCY="1",
            SECRET_KEY="browser-acceptance-only-not-a-real-secret-key",
            PYTHONUTF8="1", PYTHONIOENCODING="utf-8",
            VIDEO_PULLER_PROCESS_HELPER=str(self.package / "tools/vp-process.exe"),
            VP_UI_FIXTURE_DIR=str(self.tools), POLL_INTERVAL_MS="1000",
        )
        self.log = open(self.root / "server.log", "wb")
        shell = Path(os.environ["WINDIR"]) / "System32/WindowsPowerShell/v1.0/powershell.exe"
        arguments = ["run", "--owner", str(os.getpid()), "--state", str(self.root / "owned-server"),
                     "--quiet-ready", "--", str(shell), "-NoLogo", "-NoProfile", "-NonInteractive",
                     "-ExecutionPolicy", "Bypass", "-File", str(self.package / "shipment-host.ps1"),
                     "-Entrypoint", str(self.package / "shipment/entrypoint.ps1")]
        self.server = subprocess.Popen([environment["VIDEO_PULLER_PROCESS_HELPER"], "--stdin-argv"],
                                       stdin=subprocess.PIPE, stdout=self.log, stderr=subprocess.STDOUT,
                                       cwd=self.state, env=environment)
        self.server.stdin.write(argument_frame(arguments))
        self.server.stdin.flush()
        self.addCleanup(self.stop_server)
        deadline = time.monotonic() + 60
        opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        while time.monotonic() < deadline:
            if self.server.poll() is not None:
                self.fail("Application exited:\n" + (self.root / "server.log").read_text(errors="replace"))
            try:
                with opener.open(self.url + "/health", timeout=2) as response:
                    if json.load(response)["status"] == "ok":
                        return
            except OSError:
                pass
            time.sleep(0.2)
        self.fail("Application did not become healthy:\n" + (self.root / "server.log").read_text(errors="replace"))

    def stop_server(self):
        if self.server.poll() is None:
            self.server.stdin.close()
            try:
                self.server.wait(timeout=30)
            except subprocess.TimeoutExpired:
                self.server.kill()
                self.server.wait(timeout=10)
        self.log.close()
        self.temporary.cleanup()

    def jobs(self):
        with closing(sqlite3.connect(self.state / "video_eater.db", timeout=5)) as connection:
            return connection.execute("SELECT id, url, status, path FROM video_jobs ORDER BY created_at, id").fetchall()

    def wait_job(self, url, status, timeout=40):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            rows = [row for row in self.jobs() if row[1] == url and row[2] == status]
            if rows:
                return rows[-1]
            time.sleep(0.1)
        self.fail(f"Job did not reach {status}: {self.jobs()}\n" +
                  (self.root / "server.log").read_text(errors="replace")[-6000:])

    def assert_mobile_layout(self, page, name):
        page.set_viewport_size({"width": 390, "height": 844})
        page.screenshot(path=str(self.capture / (name + "-mobile.png")), full_page=True)
        overflow = page.evaluate("""() => ({
            width: document.documentElement.scrollWidth,
            overflowing: Array.from(document.querySelectorAll('main *')).filter(element => {
                const box = element.getBoundingClientRect();
                return box.width > 0 && box.right > innerWidth + 1;
            }).slice(0, 8).map(element => element.tagName + '.' + element.className)
        })""")
        self.assertLessEqual(overflow["width"], 391, f"{name}: {overflow}")
        page.set_viewport_size({"width": 1440, "height": 1080})

    def test_first_run_forms_files_scheduler_and_navigation(self):
        from playwright.sync_api import expect, sync_playwright

        with sync_playwright() as playwright:
            browser = playwright.chromium.launch(channel="msedge", headless=True)
            context = browser.new_context(viewport={"width": 1440, "height": 1080},
                                          permissions=["clipboard-read", "clipboard-write"])
            page = context.new_page()
            errors = []
            page.on("pageerror", lambda error: errors.append(str(error)))
            # Keep the browser test local, including accidental external navigation.
            page.route("**/*", lambda route: route.continue_()
                       if route.request.url.startswith(self.url + "/") else route.abort())
            try:
                self.assertEqual(page.goto(self.url + "/", wait_until="networkidle").status, 200)
                expect(page).to_have_title("Video Puller - Your library")
                expect(page.get_by_role("button", name="Add & start downloads", exact=True)).to_be_visible()
                expect(page.get_by_role("button", name="Add a channel to start", exact=True)).to_be_disabled()
                page.get_by_role("button", name="Copy path", exact=True).click()
                expect(page.get_by_role("button", name="Copied", exact=True)).to_be_visible()
                copied = page.evaluate("navigator.clipboard.readText()")
                self.assertTrue(os.path.samefile(copied, self.library))
                page.screenshot(path=str(self.capture / "dashboard-first-run.png"), full_page=True)

                page.locator(".setup-file-option > summary").click()
                with page.expect_download() as event:
                    page.get_by_role("link", name="Create subscriptions.txt", exact=True).click()
                download = event.value
                self.assertEqual(download.suggested_filename, "subscriptions.txt")
                starter = Path(download.path()).read_text(encoding="utf-8")
                self.assertTrue(all(not line.strip() or line.startswith("#") for line in starter.splitlines()))

                # A valid non-YouTube URL reaches server validation and preserves input.
                page.get_by_label("YouTube URL", exact=True).fill("https://example.com/not-youtube")
                page.locator("#start-downloads").uncheck()
                page.get_by_role("button", name="Add channel", exact=True).click()
                expect(page.get_by_role("alert")).to_be_visible()
                expect(page.get_by_label("YouTube URL", exact=True)).to_have_value("https://example.com/not-youtube")
                page.screenshot(path=str(self.capture / "dashboard-validation.png"), full_page=True)

                page.get_by_label("YouTube URL", exact=True).fill("https://www.youtube.com/@FirstQA")
                page.locator(".setup-name-option > summary").click()
                page.get_by_label("Display name", exact=True).fill("First Qu\u00e9bec channel")
                page.locator("#start-downloads").uncheck()
                page.get_by_role("button", name="Add channel", exact=True).click()
                expect(page.get_by_text("Channel saved", exact=True)).to_be_visible()
                self.assertFalse(page.request.get(self.url + "/health").json()["auto_download_enabled"])
                before = page.request.get(self.url + "/subscriptions/export.txt").text()
                self.assertIn("First Qu\u00e9bec channel = https://www.youtube.com/@FirstQA", before)

                # Invalid import is all-or-nothing; the file controls remain visible for recovery.
                page.locator(".setup-file-option > summary").click()
                page.locator("#subscription-file").set_input_files({
                    "name": "subscriptions.txt", "mimeType": "text/plain",
                    "buffer": b"New = https://www.youtube.com/@NotImportedQA\nnot a URL\n",
                })
                page.get_by_label("Start automatic downloads after importing", exact=True).uncheck()
                page.get_by_role("button", name="Import subscriptions.txt", exact=True).click()
                expect(page.get_by_role("alert")).to_contain_text("Line 2")
                expect(page.locator("#subscription-file")).to_be_visible()
                self.assertEqual(page.evaluate("document.activeElement.id"), "subscription-file")
                self.assertEqual(page.request.get(self.url + "/subscriptions/export.txt").text(), before)

                for invalid_bytes, expected_error in (
                    (b"\xff\xfeN\x00o\x00t\x00e\x00p\x00a\x00d\x00", "UTF-8"),
                    (b"#" + b"x" * 262144, "smaller than 256 KiB"),
                ):
                    page.locator("#subscription-file").set_input_files({
                        "name": "subscriptions.txt", "mimeType": "text/plain", "buffer": invalid_bytes,
                    })
                    page.get_by_role("button", name="Import subscriptions.txt", exact=True).click()
                    expect(page.get_by_role("alert")).to_contain_text(expected_error)
                    expect(page.locator("#subscription-file")).to_be_visible()
                    self.assertEqual(page.evaluate("document.activeElement.id"), "subscription-file")
                    self.assertEqual(page.request.get(self.url + "/subscriptions/export.txt").text(), before)

                page.locator("#subscription-file").set_input_files({
                    "name": "subscriptions.txt", "mimeType": "text/plain",
                    "buffer": ("\ufeff# Notepad UTF-8 with BOM\r\nSecond = https://www.youtube.com/@SecondQA\r\n"
                               "Renamed duplicate = https://www.youtube.com/@FirstQA\r\n").encode("utf-8"),
                })
                page.get_by_label("Start automatic downloads after importing", exact=True).uncheck()
                page.get_by_role("button", name="Import subscriptions.txt", exact=True).click()
                expect(page.get_by_text("Subscriptions imported", exact=True)).to_be_visible()
                exported = page.request.get(self.url + "/subscriptions/export.txt").text()
                self.assertIn("First Qu\u00e9bec channel =", exported)
                self.assertIn("Second =", exported)
                self.assertEqual(exported.count("https://"), 2)
                page.locator(".setup-file-option > summary").click()
                with page.expect_download() as event:
                    page.get_by_role("link", name="Download my current list", exact=True).click()
                self.assertEqual(Path(event.value.path()).read_text(encoding="utf-8"), exported)
                page.screenshot(path=str(self.capture / "dashboard-saved-subscriptions.png"), full_page=True)

                # An existing custom interval must survive opening and saving
                # the form; it must not silently become the first select option.
                response = page.request.post(self.url + "/subscriptions/settings", form={
                    "poll_interval_minutes": "93", "workers": "1", "days": "0", "skip_restricted": "true",
                }, headers={"Origin": self.url})
                self.assertEqual(response.status, 200)
                page.goto(self.url + "/subscriptions")
                page.locator(".setup-advanced > summary").click()
                schedule = page.locator("form[action='/subscriptions/settings']")
                expect(schedule.locator("[name='poll_interval_minutes']")).to_have_value("93")
                schedule.locator("button[type='submit']").click()
                expect(page.get_by_text("Settings saved", exact=True)).to_be_visible()
                page.locator(".setup-advanced > summary").click()
                expect(page.locator("[name='poll_interval_minutes']")).to_have_value("93")
                expect(page.locator("[name='days']")).to_have_value("0")
                page.screenshot(path=str(self.capture / "subscription-settings.png"), full_page=True)

                # Model a file left by an interrupted downloader. The actual
                # post-poll reconciliation must discover it and update the live
                # library, without inserting a test-only database row.
                sample = self.library / "First Qu\u00e9bec channel" / "Season 2026" / "acceptance.mp4"
                sample.parent.mkdir(parents=True)
                sample.write_bytes(b"Offline reconciliation fixture, not a network download.")
                sample.with_suffix(".info.json").write_text(json.dumps({
                    "id": "AbcDef12345", "title": "Offline acceptance video",
                    "channel": "First Qu\u00e9bec channel", "channel_id": "UC" + "A" * 22,
                    "upload_date": "20261129", "duration": 83,
                    "webpage_url": "https://www.youtube.com/watch?v=AbcDef12345",
                    "description": "A saved video recovered by the real library reconciler. Unicode: Qu\u00e9bec / \u6f22\u5b57.",
                    "view_count": 1234,
                }, ensure_ascii=False), encoding="utf-8")

                page.get_by_role("button", name="Start automatic downloads", exact=True).click()
                expect(page.locator("#subscription-live")).to_contain_text("Checking channels", timeout=20000)
                page.get_by_role("button", name="Pause automatic checks", exact=True).click()
                expect(page.locator("#subscription-live")).to_contain_text("future checks paused", timeout=10000)
                expect(page.locator("#subscription-live")).to_contain_text("Automatic downloads are paused", timeout=30000)
                self.assertFalse(page.request.get(self.url + "/health").json()["auto_download_enabled"])
                expect(page.locator(".feed-title")).to_contain_text("Offline acceptance video", timeout=15000)
                expect(page.locator(".feed-status")).to_have_text("Downloaded")
                page.locator(".feed-description > summary").click()
                expect(page.locator(".feed-description")).to_contain_text("real library reconciler")
                expect(page.locator(".feed-source-link")).to_have_attribute("href", "https://www.youtube.com/watch?v=AbcDef12345")
                page.screenshot(path=str(self.capture / "library-populated.png"), full_page=True)
                page.get_by_role("button", name="Start automatic downloads", exact=True).click()
                expect(page.get_by_role("button", name="Check now", exact=True)).to_be_enabled(timeout=30000)
                (self.tools / "fail-subscriptions").write_text("Deliberate offline failure", encoding="utf-8")
                page.get_by_role("button", name="Check now", exact=True).click()
                expect(page.get_by_text("Channel check requested", exact=True)).to_be_visible()
                page.get_by_role("button", name="Pause automatic checks", exact=True).click()
                expect(page.locator("#subscription-live")).to_contain_text("Automatic downloads are paused", timeout=30000)
                expect(page.locator(".setup-check-errors")).to_be_visible(timeout=10000)
                page.locator(".setup-check-errors > summary").click()
                expect(page.locator(".setup-check-errors")).to_contain_text("Offline acceptance fixture failure")
                expect(page.locator(".feed-title")).to_contain_text("Offline acceptance video")
                self.assertTrue(sample.is_file(), "A failed check must preserve existing media")
                page.screenshot(path=str(self.capture / "library-check-error.png"), full_page=True)

                for name in ("Download a video", "Download queue", "History", "Advanced settings", "Your library"):
                    with page.expect_navigation(wait_until="domcontentloaded") as navigation:
                        page.locator("nav").get_by_role("link", name=name, exact=True).click()
                    response = navigation.value
                    self.assertEqual(response.status, 200, name)
                    self.assertTrue(page.title().startswith("Video Puller - "), name)
                page.set_viewport_size({"width": 390, "height": 844})
                page.goto(self.url + "/", wait_until="networkidle")
                self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), 391)
                page.screenshot(path=str(self.capture / "dashboard-mobile.png"), full_page=True)
                self.assertEqual(errors, [], "Browser JavaScript errors")
                with closing(sqlite3.connect(self.state / "video_eater.db")) as connection:
                    self.assertEqual(connection.execute("PRAGMA quick_check").fetchone(), ("ok",))
            except Exception:
                page.screenshot(path=str(self.capture / "dashboard-failure.png"), full_page=True)
                self.report_server_log()
                raise
            finally:
                context.close()
                browser.close()

    def test_settings_download_queue_history_retry_and_invalid_forms(self):
        from playwright.sync_api import expect, sync_playwright

        with sync_playwright() as playwright:
            browser = playwright.chromium.launch(channel="msedge", headless=True)
            context = browser.new_context(viewport={"width": 1440, "height": 1080})
            page = context.new_page()
            errors = []
            page.on("pageerror", lambda error: errors.append(str(error)))
            page.route("**/*", lambda route: route.continue_()
                       if route.request.url.startswith(self.url + "/") else route.abort())
            try:
                # The settings page must persist its controls and apply them to
                # a subsequently dispatched job, not merely repaint the form.
                page.goto(self.url + "/settings", wait_until="networkidle")
                output = self.media / "Other-site downloads Qu\u00e9bec"
                output.mkdir(parents=True)
                page.get_by_label("Output Directory", exact=True).fill(str(output))
                page.get_by_label("Format Selection", exact=True).fill("best[height<=720]")
                page.get_by_label("Max File Size", exact=True).fill("750M")
                page.get_by_text("Audio Only Mode", exact=True).click()
                expect(page.locator("#audio_only")).to_be_checked()
                page.get_by_label("Audio Format", exact=True).select_option("opus")
                page.get_by_text("Allow Playlists", exact=True).click()
                expect(page.locator("#allow_playlist")).to_be_checked()
                if page.locator("#use_channel_folders").is_checked():
                    page.get_by_text("Organize by Channel", exact=True).click()
                page.get_by_label("Download Timeout", exact=True).fill("11")
                page.get_by_label("Rate Limit Delay", exact=True).fill("750")
                page.get_by_label("Bandwidth Limit", exact=True).fill("2M")
                page.get_by_role("button", name="Save Settings", exact=True).click()
                expect(page.get_by_role("status")).to_contain_text("saved")
                page.reload(wait_until="networkidle")
                self.assertTrue(os.path.samefile(page.locator("#output_directory").input_value(), output))
                expect(page.locator("#format")).to_have_value("best[height<=720]")
                expect(page.locator("#max_filesize")).to_have_value("750M")
                expect(page.locator("#audio_only")).to_be_checked()
                expect(page.locator("#audio_format")).to_have_value("opus")
                expect(page.locator("#allow_playlist")).to_be_checked()
                expect(page.locator("#use_channel_folders")).not_to_be_checked()
                expect(page.locator("#download_timeout_minutes")).to_have_value("11")
                expect(page.locator("#rate_limit_delay_ms")).to_have_value("750")
                expect(page.locator("#bandwidth_limit")).to_have_value("2M")
                page.screenshot(path=str(self.capture / "settings-saved.png"), full_page=True)
                self.assert_mobile_layout(page, "settings")

                page.locator("#max_filesize").fill("not-a-size")
                page.get_by_role("button", name="Save Settings", exact=True).click()
                expect(page.get_by_role("alert")).to_be_visible()
                expect(page.locator("#max_filesize")).to_have_value("not-a-size")
                self.assertTrue(os.path.samefile(page.locator("#output_directory").input_value(), output))
                page.screenshot(path=str(self.capture / "settings-validation.png"), full_page=True)
                page.goto(self.url + "/settings")
                expect(page.locator("#max_filesize")).to_have_value("750M")

                page.goto(self.url + "/download", wait_until="networkidle")
                self.assertTrue(os.path.samefile(page.locator(".download-dir-banner .path").inner_text().strip(), output))
                # There must be no per-request options that the server ignores.
                expect(page.locator("form[action='/jobs'] [name='quality']")).to_have_count(0)
                single = page.locator("form[action='/jobs']")
                reached_url = False
                for _ in range(16):
                    page.keyboard.press("Tab")
                    if page.evaluate("document.activeElement.matches('form[action=\"/jobs\"] input[name=\"url\"]')"):
                        reached_url = True
                        break
                self.assertTrue(reached_url, "The video URL field must be reachable with Tab")
                page.keyboard.type("ftp://example.com/unsupported")
                single.locator("button[type='submit']").click()
                expect(page.get_by_role("alert")).to_be_visible()
                expect(page.locator("form[action='/jobs'] input[name='url']")).to_have_value("ftp://example.com/unsupported")
                self.assertEqual(self.jobs(), [])

                page.locator("details:has(form[action='/jobs/batch']) > summary").click()
                batch = page.locator("form[action='/jobs/batch']")
                bad_batch = "https://example.com/must-not-be-queued\nnot a URL"
                batch.locator("textarea[name='urls']").fill(bad_batch)
                batch.locator("button[type='submit']").click()
                expect(page.get_by_role("alert")).to_be_visible()
                expect(page.locator("form[action='/jobs/batch'] textarea[name='urls']")).to_have_value(bad_batch)
                expect(page.locator("form[action='/jobs/batch'] textarea[name='urls']")).to_be_visible()
                self.assertEqual(self.jobs(), [])
                page.screenshot(path=str(self.capture / "download-validation.png"), full_page=True)

                success_url = "https://example.com/slow-success"
                page.locator("form[action='/jobs'] input[name='url']").fill(success_url)
                page.locator("form[action='/jobs'] button[type='submit']").click()
                expect(page).to_have_url(self.url + "/queue")
                expect(page.locator(".status-badge")).to_contain_text("Downloading", timeout=20000)
                page.screenshot(path=str(self.capture / "queue-active.png"), full_page=True)
                self.assert_mobile_layout(page, "queue-active")
                # Automatic refresh must keep an active job visible, then show
                # completion without asking the user to reload the queue.
                expect(page.get_by_text("Queue is empty", exact=True)).to_be_visible(timeout=30000)
                completed = self.wait_job(success_url, "completed")
                self.assertTrue(Path(completed[3]).is_file())
                self.assertTrue(Path(completed[3]).resolve().is_relative_to(output.resolve()))
                arguments = (self.tools / "slow-success.args").read_text(encoding="utf-8").splitlines()
                self.assertIn("--extract-audio", arguments)
                self.assertEqual(arguments[arguments.index("--audio-format") + 1], "opus")
                self.assertEqual(arguments[arguments.index("--max-filesize") + 1], "750M")
                self.assertEqual(arguments[arguments.index("--limit-rate") + 1], "2M")
                self.assertIn("--yes-playlist", arguments)
                self.assertNotIn("%(channel)s/", arguments[arguments.index("--output") + 1])

                page.goto(self.url + "/download")
                retry_url = "https://example.com/retry-once"
                page.locator("form[action='/jobs'] input[name='url']").fill(retry_url)
                page.locator("form[action='/jobs'] button[type='submit']").click()
                self.wait_job(retry_url, "failed")
                page.goto(self.url + "/history", wait_until="networkidle")
                expect(page.locator(".status-badge")).to_have_count(2)
                page.get_by_role("link", name="Completed", exact=True).click()
                expect(page.locator(".status-badge")).to_have_count(1)
                expect(page.locator(".status-badge")).to_have_text("Completed")
                expect(page.get_by_role("button", name="Show in Folder", exact=True)).to_be_visible()
                self.assert_mobile_layout(page, "history-completed")
                with page.expect_navigation(wait_until="domcontentloaded", timeout=15000) as folder_action:
                    page.get_by_role("button", name="Show in Folder", exact=True).click()
                self.assertEqual(folder_action.value.status, 200)
                page.get_by_role("link", name="Failed", exact=True).click()
                expect(page.locator(".status-badge")).to_have_count(1)
                expect(page.locator(".status-badge")).to_have_text("Failed")
                expect(page.get_by_text(
                    "Download failed with exit code 1: Deliberate offline fixture failure for the Retry UI.",
                    exact=False,
                )).to_be_visible()
                page.screenshot(path=str(self.capture / "history-failed.png"), full_page=True)
                page.get_by_role("button", name="Retry", exact=True).click()
                expect(page).to_have_url(self.url + "/queue")
                self.wait_job(retry_url, "completed")
                page.goto(self.url + "/history?filter=completed")
                expect(page.locator(".status-badge")).to_have_count(2)
                page.get_by_role("link", name="All", exact=True).click()
                expect(page.locator(".status-badge")).to_have_count(3)

                # A valid batch really queues both entries, and all entries can
                # be found in history after the real worker processes them.
                page.goto(self.url + "/download")
                page.locator("details:has(form[action='/jobs/batch']) > summary").click()
                page.locator("form[action='/jobs/batch'] textarea[name='urls']").fill(
                    "https://example.com/batch-one\nhttps://example.com/batch-two")
                page.locator("form[action='/jobs/batch'] button[type='submit']").click()
                expect(page).to_have_url(self.url + "/queue")
                self.wait_job("https://example.com/batch-one", "completed")
                self.wait_job("https://example.com/batch-two", "completed")

                page.goto(self.url + "/download")
                with page.expect_navigation(wait_until="domcontentloaded", timeout=15000) as folder_action:
                    page.get_by_role("button", name="Open Folder", exact=True).click()
                self.assertEqual(folder_action.value.status, 200)

                # A manual YouTube request uses the same saved list and its
                # visible start choice; it never creates a competing worker job.
                job_count = len(self.jobs())
                page.goto(self.url + "/download")
                page.locator("form[action='/jobs'] input[name='url']").fill("https://www.youtube.com/watch?v=AbcDef12345")
                page.locator("form[action='/jobs'] input[name='start_downloads']").uncheck()
                page.locator("form[action='/jobs'] button[type='submit']").click()
                expect(page).to_have_url(re.compile(re.escape(self.url) + "/subscriptions"))
                self.assertIn("AbcDef12345", page.request.get(self.url + "/subscriptions/export.txt").text())
                self.assertFalse(page.request.get(self.url + "/health").json()["auto_download_enabled"])
                self.assertEqual(len(self.jobs()), job_count)
                page.goto(self.url + "/download")
                page.locator("form[action='/jobs'] input[name='url']").fill("https://www.youtube.com/watch?v=ZyxWvu98765")
                page.locator("form[action='/jobs'] input[name='start_downloads']").check()
                page.locator("form[action='/jobs'] button[type='submit']").click()
                expect(page.locator("#subscription-live")).to_contain_text("Checking channels", timeout=20000)
                page.get_by_role("button", name="Pause automatic checks", exact=True).click()
                self.assertEqual(len(self.jobs()), job_count)
                page.goto(self.url + "/download")
                page.screenshot(path=str(self.capture / "download-page.png"), full_page=True)
                self.assert_mobile_layout(page, "download")
                self.assertEqual(errors, [], "Browser JavaScript errors")
            except Exception:
                page.screenshot(path=str(self.capture / "other-pages-failure.png"), full_page=True)
                self.report_server_log()
                raise
            finally:
                context.close()
                browser.close()


if __name__ == "__main__":
    unittest.main()
