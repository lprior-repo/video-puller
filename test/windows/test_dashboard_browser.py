"""Exercise the shipped dashboard in Edge against the real Windows application.

Only the two download commands are controlled fixtures. The bundled BEAM runtime,
SQLite, HTTP handlers, scheduler, forms and browser scripts are real; no request
is sent to YouTube. Screenshots capture the first run, saved list and mobile view.
"""
from contextlib import closing
import json
import os
from pathlib import Path
import socket
import sqlite3
import struct
import subprocess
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
    def setUp(self):
        self.package = Path(os.environ["VIDEO_PULLER_WINDOWS_PACKAGE"]).resolve()
        self.temporary = tempfile.TemporaryDirectory(prefix="VP browser acceptance ")
        self.root = Path(self.temporary.name)
        self.state = self.root / "Private state"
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
            else {
                using (SHA256 hash = SHA256.Create())
                    Console.WriteLine("UC" + BitConverter.ToString(hash.ComputeHash(Encoding.UTF8.GetBytes(args[args.Length - 1]))).Replace("-", "").Substring(0, 22));
                Console.WriteLine("Acceptance channel");
            }
        } else {
            Console.WriteLine("Local browser acceptance fixture; no network access.");
            Thread.Sleep(3000);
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

                page.get_by_role("button", name="Start automatic downloads", exact=True).click()
                expect(page.locator("#subscription-live")).to_contain_text("Checking channels", timeout=20000)
                page.get_by_role("button", name="Pause automatic checks", exact=True).click()
                expect(page.locator("#subscription-live")).to_contain_text("future checks paused", timeout=10000)
                expect(page.locator("#subscription-live")).to_contain_text("Automatic downloads are paused", timeout=30000)
                self.assertFalse(page.request.get(self.url + "/health").json()["auto_download_enabled"])
                page.get_by_role("button", name="Start automatic downloads", exact=True).click()
                expect(page.get_by_role("button", name="Check now", exact=True)).to_be_enabled(timeout=30000)
                page.get_by_role("button", name="Check now", exact=True).click()
                expect(page.get_by_text("Channel check requested", exact=True)).to_be_visible()
                page.get_by_role("button", name="Pause automatic checks", exact=True).click()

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
                print((self.root / "server.log").read_text(errors="replace")[-12000:])
                raise
            finally:
                context.close()
                browser.close()


if __name__ == "__main__":
    unittest.main()
