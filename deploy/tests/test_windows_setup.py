"""Execute the actual Setup.exe through install, desktop upgrade and removal."""
from contextlib import closing
import hashlib
import json
import os
from pathlib import Path
import socket
import sqlite3
import subprocess
import sys
import tempfile
import time
import unittest
import urllib.error
import urllib.parse
import urllib.request

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "test/windows"))
import window_ui


def caption(value):
    return " ".join(value.replace("&", "").split())


def wait_button(process, text, timeout=30):
    try:
        return window_ui.wait_window({process.pid}, lambda window: any(
            child.visible and child.enabled and caption(child.title) == text
            for child in window_ui.children(window)), timeout=timeout)
    except AssertionError as error:
        diagnostics = capture_setup_windows(process, "wait-failure")
        failure = AssertionError(f"{error}\nWaiting for {text!r}. Setup windows: {diagnostics}")
        failure.setup_diagnostics = True
        raise failure from error


def capture_setup_windows(process, label):
    """Capture only this test's observed process tree, with bounded PrintWindow."""
    directory = Path(os.environ.get("VIDEO_PULLER_SETUP_CAPTURE_DIR", tempfile.gettempdir()))
    directory.mkdir(parents=True, exist_ok=True)
    description = []
    for index, window in enumerate(window_ui.windows(window_ui.descendants({process.pid}))):
        # A setup failure can display a plain modal before the wizard exists.
        # Its child text is more useful than the generic top-level "Setup" title.
        controls = window_ui.children(window)
        entry = {"window": vars(window), "controls": [vars(child) for child in controls]}
        if index < 3:
            try:
                window_ui.capture_window(window, directory / f"{label}-{process.pid}-{index}.png")
            except (OSError, RuntimeError, TimeoutError, AssertionError, subprocess.TimeoutExpired) as capture_error:
                entry["capture_error"] = str(capture_error)
        description.append(entry)
    encoded = json.dumps(description, ensure_ascii=True, indent=2)
    (directory / f"{label}-{process.pid}.json").write_text(encoded, encoding="utf-8")
    return encoded


def stop_test_process(process):
    if process.poll() is None:
        subprocess.run(["taskkill.exe", "/PID", str(process.pid), "/T", "/F"],
                       capture_output=True, timeout=15)
        process.wait(timeout=15)


def jellyfin_registrations():
    import winreg
    found = []
    for view in (winreg.KEY_WOW64_32KEY, winreg.KEY_WOW64_64KEY):
        try:
            with winreg.OpenKey(winreg.HKEY_LOCAL_MACHINE, r"Software\Jellyfin\Server", 0, winreg.KEY_READ | view) as key:
                found.append(winreg.QueryValueEx(key, "InstallFolder")[0])
        except FileNotFoundError:
            pass
    return found


@unittest.skipUnless(os.name == "nt" and os.environ.get("VIDEO_PULLER_WINDOWS_SETUP"),
                     "Requires the compiled Windows Setup.exe")
class WindowsSetupLifecycleTest(unittest.TestCase):
    def setUp(self):
        self.setup = Path(os.environ["VIDEO_PULLER_WINDOWS_SETUP"]).resolve()
        self.temporary = tempfile.TemporaryDirectory(prefix="VP setup Qu\u00e9bec ")
        self.base = Path(self.temporary.name).resolve()
        self.install = self.base / "Application Files"
        self.media = self.base / "My Videos Qu\u00e9bec"
        self.state = self.install / "state"
        self.desktop = None
        self.setup_count = 0
        self.uninstall_count = 0
        with socket.socket() as listener:
            listener.bind(("127.0.0.1", 0))
            self.port = listener.getsockname()[1]
        self.url = f"http://127.0.0.1:{self.port}"
        self.programs = Path(os.environ["APPDATA"]) / "Microsoft/Windows/Start Menu/Programs"
        self.menu_link = self.programs / "Video Puller.lnk"
        self.startup_link = self.programs / "Startup/Video Puller.lnk"
        self.captures = Path(os.environ.get("VIDEO_PULLER_SETUP_CAPTURE_DIR", str(self.base / "screenshots")))

    def run_setup(self, *options):
        self.setup_count += 1
        log = self.base / f"setup-{self.setup_count}.log"
        result = subprocess.run([str(self.setup), "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/SP-",
                                 f"/DIR={self.install}", f"/LOG={log}", *options],
                                capture_output=True, timeout=600)
        self.assertEqual(result.returncode, 0, log.read_text(encoding="utf-8", errors="replace") if log.exists() else repr(result))

    def start(self):
        self.desktop = subprocess.Popen([str(self.install / "VideoPuller.exe"), "--background"])
        self.wait_for_health()

    def wait_for_health(self):
        deadline = time.monotonic() + 70
        while time.monotonic() < deadline:
            if self.desktop is not None and self.desktop.poll() is not None:
                self.fail("Desktop launcher exited before health became ready")
            try:
                with urllib.request.urlopen(self.url + "/health", timeout=2) as response:
                    health = json.load(response)
                self.assertEqual(health["database"], "connected")
                return
            except (OSError, urllib.error.URLError):
                time.sleep(0.2)
        self.fail("Installed desktop launcher did not start the service")

    def interactive_setup(self, preview=False):
        self.setup_count += 1
        self.captures.mkdir(parents=True, exist_ok=True)
        log = self.captures / f"setup-interactive-{self.setup_count}.log"
        # Preselect the normal task through Inno's supported argument, then
        # exercise every subsequent user-visible integration step below.
        tasks = "/TASKS=" if preview else "/TASKS=jellyfin"
        process = subprocess.Popen([str(self.setup), "/SP-", "/NORESTART", f"/DIR={self.install}",
                                    f"/MEDIADIR={self.media}", f"/PORT={self.port}", "/MINFREEGB=1", tasks,
                                    f"/LOG={log}"])
        try:
            window = wait_button(process, "Next", timeout=60)
            if preview:
                self.assertTrue(any(child.visible and "Where should your videos go?" in child.title
                                    for child in window_ui.children(window)))
                window_ui.capture_window(window, self.captures / "setup-video-folder.png")
                window_ui.click_button(window, "Next")
                # Wait for the media page to be replaced by the task choices.
                window = window_ui.wait_window({process.pid}, lambda item: any(
                    child.visible and child.class_name == "TNewCheckListBox"
                    for child in window_ui.children(item)))
            window_ui.click_button(window, "Next")
            window = wait_button(process, "Install")
            window_ui.capture_window(window, self.captures / ("setup-ready.png" if preview else "setup-update-ready.png"))
            if preview:
                window_ui.click_button(window, "Cancel")
                confirmation = wait_button(process, "Yes")
                window_ui.click_button(confirmation, "Yes")
                process.wait(timeout=30)
                self.assertFalse((self.install / "installation.json").exists())
                return
            self.assertEqual(jellyfin_registrations(), [], "Integrated vendor flow requires a clean disposable runner")
            window_ui.click_button(window, "Install")
            self.cancel_integrated_jellyfin_and_continue(process)
            window = wait_button(process, "Finish", timeout=600)
            window_ui.capture_window(window, self.captures / "setup-finished.png")
            # Exercise the default Finish -> Open app path, including the tray
            # launcher; only the runner's local dashboard is opened.
            window_ui.click_button(window, "Finish")
            self.assertEqual(process.wait(timeout=30), 0)
            self.wait_for_health()
        except Exception as error:
            # Diagnostics must survive the isolated installation's cleanup.
            if not getattr(error, "setup_diagnostics", False):
                capture_setup_windows(process, "interactive-failure")
            if log.exists():
                tail = log.read_text(encoding="utf-8", errors="replace")[-24000:]
                print("Interactive Setup log:\n" + tail.encode("ascii", "backslashreplace").decode("ascii"))
            raise
        finally:
            stop_test_process(process)

    def cancel_integrated_jellyfin_and_continue(self, process):
        def explanation_contains(message):
            return lambda item: any(message in child.title for child in window_ui.children(item))

        offer = window_ui.wait_window({process.pid}, explanation_contains("Install Jellyfin now?"), timeout=45)
        window_ui.capture_window(offer, self.captures / "setup-jellyfin-offer.png")
        window_ui.click_button(offer, "Yes")
        vendor = window_ui.wait_window({process.pid}, lambda item: "Jellyfin" in item.title and any(
            child.visible and child.enabled and caption(child.title) == "Next >"
            for child in window_ui.children(item)), timeout=90)
        window_ui.capture_window(vendor, self.captures / "setup-bundled-jellyfin.png")
        # Stop at the vendor's welcome page. This verifies the real bundled
        # launch without silently creating a Windows service in CI.
        window_ui.close_window(vendor)
        cancellation = wait_button(process, "Yes")
        self.assertIn("Jellyfin", cancellation.title)
        window_ui.click_button(cancellation, "Yes")
        recovery = window_ui.wait_window({process.pid}, explanation_contains(
            "Continue installing Video Puller without Jellyfin?"), timeout=45)
        window_ui.capture_window(recovery, self.captures / "setup-jellyfin-cancel-recovery.png")
        window_ui.click_button(recovery, "Yes")
        self.assertEqual(jellyfin_registrations(), [])

    def stopped_by_setup(self):
        self.desktop.wait(timeout=20)
        self.desktop = None
        with self.assertRaises((OSError, urllib.error.URLError)):
            urllib.request.urlopen(self.url + "/health", timeout=2)

    def uninstall(self):
        uninstallers = list(self.install.glob("unins*.exe"))
        if not uninstallers:
            return
        self.assertEqual(len(uninstallers), 1)
        self.uninstall_count += 1
        self.captures.mkdir(parents=True, exist_ok=True)
        log = self.captures / f"uninstall-{self.uninstall_count}.log"
        result = subprocess.run([str(uninstallers[0]), "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", f"/LOG={log}"],
                                capture_output=True, timeout=120)
        self.assertEqual(result.returncode, 0, log.read_text(encoding="utf-8", errors="replace") if log.exists() else repr(result))
        # Inno deliberately returns from its first phase before its second
        # phase removes unins.exe and closes the log. Waiting only for the
        # subprocess races teardown/reinstallation with that remaining work.
        completed_log = log.with_name(log.stem + "-completed.log")
        deadline = time.monotonic() + 30
        content = ""
        while time.monotonic() < deadline:
            content = log.read_text(encoding="utf-8-sig", errors="replace") if log.exists() else ""
            remaining = [path for path in self.install.glob("unins*")
                         if path.suffix.lower() in (".exe", ".dat", ".msg")]
            if not remaining and "Removed all? Yes" in content:
                try:
                    # The native log denies delete sharing until it closes;
                    # a successful rename proves the second phase released it.
                    log.rename(completed_log)
                    break
                except PermissionError:
                    pass
            time.sleep(0.1)
        else:
            self.fail("Inno's second uninstall phase did not finish within 30 seconds:\n" + content)
        self.assertFalse((self.install / "VideoPuller.exe").exists())
        self.assertFalse((self.install / "releases").exists())
        self.assertFalse(self.menu_link.exists())
        if self.desktop is not None:
            self.stopped_by_setup()

    def tearDown(self):
        try:
            if self.desktop is not None and (self.install / "VideoPuller.exe").exists():
                subprocess.run([str(self.install / "VideoPuller.exe"), "--quit"], check=True, timeout=65)
                self.desktop.wait(timeout=20)
                self.desktop = None
            self.uninstall()
        finally:
            self.temporary.cleanup()

    def test_setup_install_running_upgrade_preserving_uninstall_and_reinstall(self):
        self.interactive_setup(preview=True)
        self.run_setup(f"/MEDIADIR={self.media}", f"/PORT={self.port}", "/MINFREEGB=1", "/TASKS=startup")
        self.assertTrue((self.install / "VideoPuller.exe").is_file())
        self.assertTrue(self.menu_link.is_file())
        self.assertTrue(self.startup_link.is_file())
        config_path = self.state / "windows-config.json"
        original = json.loads(config_path.read_text(encoding="utf-8"))
        self.assertTrue(os.path.samefile(original["media_directory"], self.media))
        self.assertEqual(original["port"], self.port)
        self.assertFalse(original["jellyfin"]["delete_watched"])
        channels = self.state / "ytdl-sub/channels.txt"
        channels.write_text("# My subscription list stays here\n", encoding="utf-8")
        media_file = self.media / "library/keep-this-file.txt"
        media_file.write_text("Downloaded media must survive", encoding="utf-8")
        backup = self.install / "backups/keep-this-backup.txt"
        backup.write_text("Preserved backup", encoding="utf-8")
        self.start()
        data = urllib.parse.urlencode({"poll_interval_minutes": "93", "workers": "1", "days": "0"}).encode()
        request = urllib.request.Request(self.url + "/subscriptions/settings", data=data,
                                         headers={"Content-Type": "application/x-www-form-urlencoded", "Origin": self.url})
        with urllib.request.urlopen(request, timeout=15) as response:
            self.assertEqual(response.status, 200)
        # Setup must close only this desktop installation before replacing files.
        # The empty tasks list also exercises disabling a previously owned startup shortcut.
        self.run_setup("/TASKS=")
        self.stopped_by_setup()
        upgraded = json.loads(config_path.read_text(encoding="utf-8"))
        self.assertEqual(upgraded, original)
        self.assertFalse(self.startup_link.exists())
        database = self.state / "video_eater.db"
        with closing(sqlite3.connect(database)) as connection:
            self.assertEqual(connection.execute("SELECT poll_interval_minutes FROM subscription_config WHERE id=1").fetchone(), (93,))
        self.start()
        self.uninstall()
        self.assertFalse(self.menu_link.exists())
        self.assertFalse((self.install / "VideoPuller.exe").exists())
        self.assertFalse((self.install / "releases").exists())
        self.assertTrue(database.is_file())
        self.assertTrue(backup.is_file())
        self.assertEqual(media_file.read_text(encoding="utf-8"), "Downloaded media must survive")
        self.assertEqual(channels.read_text(encoding="utf-8"), "# My subscription list stays here\n")
        self.interactive_setup()
        self.assertEqual(json.loads(config_path.read_text(encoding="utf-8")), original)
        self.uninstall()


@unittest.skipUnless(os.name == "nt" and os.environ.get("VIDEO_PULLER_WINDOWS_SETUP"),
                     "Requires the bundled official Jellyfin installer on Windows")
class JellyfinVendorWizardTest(unittest.TestCase):
    def test_exact_vendor_wizard_launches_and_cancels_without_installing_a_service(self):
        directory = Path(os.environ["VIDEO_PULLER_WINDOWS_SETUP"]).resolve().parent
        installer = directory / "setup-dependencies/Jellyfin-Setup.exe"
        lock = json.loads((ROOT / "deploy/windows/setup-dependencies.lock.json").read_text())
        with installer.open("rb") as file:
            self.assertEqual(hashlib.file_digest(file, "sha256").hexdigest(), lock["artifacts"]["jellyfin"]["sha256"])

        self.assertEqual(jellyfin_registrations(), [], "Vendor wizard test requires a clean disposable runner")
        process = subprocess.Popen([str(installer)])
        try:
            window = wait_button(process, "Next >", timeout=45)
            self.assertIn("Jellyfin", window.title)
            captures = Path(os.environ.get("VIDEO_PULLER_SETUP_CAPTURE_DIR", tempfile.gettempdir()))
            window_ui.capture_window(window, captures / "jellyfin-official-wizard.png")
            window_ui.close_window(window)
            confirmation = wait_button(process, "Yes")
            window_ui.click_button(confirmation, "Yes")
            process.wait(timeout=30)
            self.assertEqual(jellyfin_registrations(), [])
        finally:
            stop_test_process(process)


if __name__ == "__main__":
    unittest.main()
