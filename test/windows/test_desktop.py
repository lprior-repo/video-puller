"""Real Windows desktop acceptance: UI controls, ownership and crash cleanup.

Uses a private installation of VIDEO_PULLER_WINDOWS_PACKAGE. It never enables
automatic downloads, contacts YouTube or edits the user's shortcuts/settings.
VIDEO_PULLER_DESKTOP_CAPTURE_DIR retains the real control-window screenshots.
"""

import ctypes
from ctypes import wintypes
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import threading
import time
import unittest
import urllib.error
import urllib.request

import window_ui


@unittest.skipUnless(os.name == "nt" and os.environ.get("VIDEO_PULLER_WINDOWS_PACKAGE"),
                     "requires the real Windows desktop package")
class WindowsDesktopTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.package = Path(os.environ["VIDEO_PULLER_WINDOWS_PACKAGE"]).resolve()
        cls.temporary = tempfile.TemporaryDirectory(prefix="VP desktop Qu\u00e9bec ")
        cls.base = Path(cls.temporary.name)
        cls.install = cls.base / "User Name" / "VideoPuller"
        cls.state = cls.install / "state"
        cls.media = cls.base / "Video library Qu\u00e9bec"
        cls.shell = str(Path(os.environ["WINDIR"]) / "System32/WindowsPowerShell/v1.0/powershell.exe")
        cls.executable = cls.install / "VideoPuller.exe"
        cls.capture_root = Path(os.environ.get("VIDEO_PULLER_DESKTOP_CAPTURE_DIR", str(cls.base / "captures")))
        cls.capture_root.mkdir(parents=True, exist_ok=True)
        with socket.socket() as listener:
            listener.bind(("127.0.0.1", 0))
            cls.port = listener.getsockname()[1]
        cls.url = f"http://127.0.0.1:{cls.port}"
        cls.http = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        cls.kernel = ctypes.WinDLL("kernel32", use_last_error=True)
        cls.kernel.OpenProcess.argtypes = [wintypes.DWORD, wintypes.BOOL, wintypes.DWORD]
        cls.kernel.OpenProcess.restype = wintypes.HANDLE
        cls.kernel.WaitForSingleObject.argtypes = [wintypes.HANDLE, wintypes.DWORD]
        cls.kernel.WaitForSingleObject.restype = wintypes.DWORD
        cls.kernel.CloseHandle.argtypes = [wintypes.HANDLE]
        cls.kernel.GetShortPathNameW.argtypes = [wintypes.LPCWSTR, wintypes.LPWSTR, wintypes.DWORD]
        cls.kernel.GetShortPathNameW.restype = wintypes.DWORD
        result = subprocess.run([cls.shell, "-NoLogo", "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                                 "-File", str(cls.package / "install.ps1"), "-InstallRoot", str(cls.install),
                                 "-MediaDirectory", str(cls.media), "-Port", str(cls.port), "-MinFreeGB", "1"],
                                capture_output=True, text=True, timeout=180)
        if result.returncode:
            cls.temporary.cleanup()
            raise RuntimeError(result.stdout + result.stderr)

    @classmethod
    def tearDownClass(cls):
        try:
            if cls.executable.exists():
                subprocess.run([str(cls.executable), "--quit"], check=True, timeout=55)
        finally:
            cls.temporary.cleanup()

    def setUp(self):
        self.process = None
        self.handles = []
        self.notepads = []
        self.capture = self.capture_root / self._testMethodName
        self.capture.mkdir(parents=True, exist_ok=True)

    def tearDown(self):
        try:
            try:
                for window in self.notepads:
                    if window_ui.exists(window):
                        window_ui.close_window(window)
            finally:
                if self.process is not None and self.process.poll() is None:
                    try:
                        self.quit(check=False)
                    finally:
                        if self.process.poll() is None:
                            self.process.kill()
                            self.process.wait(timeout=10)
            self.assert_handles_stopped()
            self.wait_for(lambda: all(not window_ui.exists(window) for window in self.notepads),
                          "A Notepad window opened by this test did not close", timeout=10)
        finally:
            for handle in self.handles:
                self.kernel.CloseHandle(handle)
            log = self.state / "logs/desktop.log"
            if log.exists():
                shutil.copyfile(log, self.capture / "desktop.log")
            desired = self.state / "ytdl-sub/desired-channels.txt"
            if desired.exists():
                desired.unlink()

    def health(self):
        try:
            with self.http.open(self.url + "/health", timeout=2) as response:
                return json.load(response)
        except (OSError, ValueError, urllib.error.URLError):
            return None

    def diagnostics(self):
        log = self.state / "logs/desktop.log"
        return log.read_text(encoding="utf-8", errors="replace")[-16000:] if log.exists() else "No desktop log was written."

    def capture_owned_windows(self, capture_name):
        observed = window_ui.windows(window_ui.descendants({self.process.pid}))
        details = []
        for index, window in enumerate(observed):
            item = {"window": vars(window), "controls": [vars(child) for child in window_ui.children(window)]}
            # Each PrintWindow already has a ten-second process deadline. Limit
            # failure captures to four of this test's visible owned windows.
            if index < 4:
                try:
                    window_ui.capture_window(window, self.capture / (capture_name + "-%d.png" % index))
                except Exception as error:
                    item["capture_error"] = str(error)
            details.append(item)
        text = json.dumps(details, ensure_ascii=True, indent=2)
        (self.capture / (capture_name + ".json")).write_text(text, encoding="utf-8")
        return text

    def wait_for(self, predicate, description, timeout=30, capture_name=None):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if predicate():
                return
            time.sleep(0.1)
        windows = self.capture_owned_windows(capture_name) if capture_name is not None else ""
        self.fail(description + "\n" + windows + "\n" + self.diagnostics())

    def launch(self, suffix=""):
        if suffix:
            self.capture = self.capture / suffix
            self.capture.mkdir(parents=True, exist_ok=True)
        self.process = subprocess.Popen([str(self.executable), "--background", "--capture-ui", str(self.capture)],
                                        stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    def wait_ready(self):
        def ready():
            self.assertIsNone(self.process.poll(), self.diagnostics())
            self.assertFalse((self.capture / "error.png").exists(), self.diagnostics())
            state = self.health()
            return (self.capture / "ready.png").exists() and state and state.get("status") == "ok"

        self.wait_for(ready, "Desktop did not report a healthy owned server", timeout=100)
        self.assertFalse(self.health()["auto_download_enabled"])
        return window_ui.wait_window({self.process.pid}, lambda item: item.title == "Video Puller")

    def capture_descendants(self):
        handles = []
        for pid in window_ui.descendants({self.process.pid}) - {self.process.pid}:
            handle = self.kernel.OpenProcess(0x100000, False, pid)
            if handle and self.kernel.WaitForSingleObject(handle, 0) == 258:
                handles.append(handle)
                self.handles.append(handle)
            elif handle:
                self.kernel.CloseHandle(handle)
        self.assertGreaterEqual(len(handles), 4, "Expected the contained helper, PowerShell and Erlang tree")
        return handles

    def assert_handles_stopped(self, handles=None):
        deadline = time.monotonic() + 15
        for handle in self.handles if handles is None else handles:
            remaining = max(0, int((deadline - time.monotonic()) * 1000))
            self.assertEqual(self.kernel.WaitForSingleObject(handle, remaining), 0,
                             "A process from this desktop's contained tree survived")

    def quit(self, check=True):
        result = subprocess.run([str(self.executable), "--quit"], capture_output=True, timeout=55)
        if check:
            self.assertEqual(result.returncode, 0, self.diagnostics())
        if self.process is not None:
            self.process.wait(timeout=10)
        return result

    def open_subscriptions_dialog(self, panel):
        window_ui.click_button(panel, "Subscriptions file…")
        return window_ui.wait_window({self.process.pid}, lambda item: item.title == "Save your subscriptions file")

    def open_overwrite_confirmation(self, panel, dialog, destination, capture_name):
        self.assertTrue(destination.is_file())
        window_ui.set_file_name(dialog, destination)
        window_ui.capture_window(dialog, self.capture / (capture_name + "-save-dialog.png"))
        window_ui.click_button(dialog, "Save")

        def matches(window):
            if (window.class_name != "#32770" or window.title != "Replace subscriptions file?"
                    or not window_ui.owned_by(window, panel)):
                return False
            buttons = {child.control_id for child in window_ui.children(window)
                       if child.visible and child.enabled and child.class_name.casefold() == "button"}
            return {6, 7} <= buttons  # Our native MessageBox IDYES / IDNO

        try:
            confirmation = window_ui.wait_window({self.process.pid}, matches)
        except AssertionError as error:
            self.fail(str(error) + "\n" + self.capture_owned_windows(capture_name + "-failure"))
        self.assertFalse(any(item.handle == dialog.handle for item in window_ui.windows({self.process.pid})),
                         "The file chooser remained visible behind the app confirmation")
        self.capture_owned_windows(capture_name)
        window_ui.capture_window(confirmation, self.capture / (capture_name + "-prompt.png"))
        return confirmation

    def save_subscriptions_copy(self, panel, destination, capture_name, replace_existing=False):
        with self.http.open(self.url + "/subscriptions/export.txt", timeout=5) as response:
            expected = response.read().decode("utf-8")
        original = destination.read_bytes() if replace_existing else None
        dialog = self.open_subscriptions_dialog(panel)
        if replace_existing:
            confirmation = self.open_overwrite_confirmation(panel, dialog, destination, capture_name + "-overwrite")
            self.assertEqual(destination.read_bytes(), original, "The file changed before replacement was approved")
            window_ui.invoke_dialog_button(confirmation, "Yes")
            self.wait_for(lambda: not window_ui.exists(confirmation), "The replacement confirmation did not close",
                          timeout=10, capture_name=capture_name + "-overwrite-dismissal-failure")
        else:
            window_ui.set_file_name(dialog, destination)
            window_ui.capture_window(dialog, self.capture / (capture_name + "-save-dialog.png"))
            window_ui.click_button(dialog, "Save")
        instructions = window_ui.wait_window({self.process.pid}, lambda item: item.title == "Your subscriptions file")
        self.assertTrue(any("Import subscriptions.txt" in item.title
                            for item in window_ui.children(instructions)))
        window_ui.capture_window(instructions, self.capture / (capture_name + "-instructions.png"))

        # ShellExecute launches this test's Notepad from the desktop. Enumerate
        # only its descendants. Capture its actual title before asserting the
        # destination, so a changed Save result remains diagnosable and the
        # test's own editor can still be closed on failure.
        notepad = window_ui.wait_window({self.process.pid}, lambda item:
            item.class_name.casefold() == "notepad")
        self.notepads.append(notepad)
        window_ui.capture_window(notepad, self.capture / (capture_name + "-notepad.png"))
        details = json.dumps({
            "expected_destination": str(destination),
            "actual_notepad_title": notepad.title,
            "files_in_test_destination": sorted(path.name for path in destination.parent.iterdir()),
            "desktop_log_tail": self.diagnostics(),
        }, ensure_ascii=True, indent=2)
        self.assertTrue(destination.is_file(), "The Save dialog returned a different destination:\n" + details)
        # Notepad follows the Windows preference to hide known extensions.
        # The exact saved pathname and contents are checked independently.
        self.assertIn(notepad.title, (destination.name + " - Notepad", destination.stem + " - Notepad"), details)
        self.assertEqual(destination.read_bytes().decode("utf-8"), expected, details)
        editors = [item for item in window_ui.children(notepad)
                   if item.visible and item.class_name.casefold() == "edit"]
        self.assertEqual(len(editors), 1, repr(window_ui.children(notepad)))
        self.wait_for(lambda: window_ui.read_edit_text(editors[0]).replace("\r\n", "\n") == expected.replace("\r\n", "\n"),
                      "Notepad did not show the saved UTF-8 subscription list", timeout=10)
        window_ui.invoke_dialog_button(instructions, "OK")
        self.wait_for(lambda: not window_ui.exists(instructions), "The subscriptions instructions did not close",
                      timeout=10, capture_name=capture_name + "-dismissal-failure")
        window_ui.close_window(notepad)
        self.wait_for(lambda: not window_ui.exists(notepad), "The test Notepad window did not close", timeout=10)
        self.wait_for(lambda: any(item.title == "Stop" and item.enabled for item in window_ui.children(panel)),
                      "Saving the subscriptions copy did not return to the ready window",
                      capture_name=capture_name + "-ready-failure")

    def test_background_single_instance_actual_controls_and_quit(self):
        self.launch()
        panel = self.wait_ready()
        handles = self.capture_descendants()
        # Resolve the installation through an alternate 8.3 spelling when the
        # volume supports it; both spellings must share the same desktop mutex.
        short_path = ctypes.create_unicode_buffer(32768)
        self.assertGreater(self.kernel.GetShortPathNameW(str(self.install), short_path, len(short_path)), 0)
        duplicate = subprocess.run([str(self.executable), "--background", "--install-root", short_path.value], timeout=10)
        self.assertEqual(duplicate.returncode, 0)
        self.assertIsNone(self.process.poll())
        self.assertEqual(len(list((self.state / "run/desktop").glob("*.winjob"))), 1)
        self.assertEqual(len(list((self.state / "run/server").glob("*.winjob"))), 1)

        window_ui.click_button(panel, "Stop")
        self.wait_for(lambda: (self.capture / "stopped.png").exists() and self.health() is None,
                      "The Stop button did not stop the server", timeout=45)
        self.assert_handles_stopped(handles)
        self.assertIsNone(self.process.poll(), "Stop must keep the desktop available for restart")
        (self.capture / "ready.png").unlink()
        window_ui.click_button(panel, "Start")
        self.wait_ready()
        self.capture_descendants()

        # The native action exports the existing desired list; it never offers
        # an unrelated blank source-of-truth file or edits the reconciler input.
        desired = self.state / "ytdl-sub/desired-channels.txt"
        saved = "Saved channel = https://www.youtube.com/@saved-channel\n"
        desired.write_text(saved, encoding="utf-8")
        window_ui.click_button(panel, "Subscriptions file…")
        dialog = window_ui.wait_window({self.process.pid}, lambda item: item.title == "Save your subscriptions file")
        window_ui.capture_window(dialog, self.capture / "subscriptions-save-dialog.png")
        with self.http.open(self.url + "/subscriptions/export.txt", timeout=5) as response:
            self.assertIn(saved.strip(), response.read().decode("utf-8"))
        window_ui.close_window(dialog)
        self.wait_for(lambda: any(item.title == "Stop" and item.enabled for item in window_ui.children(panel)),
                      "Cancelling the file dialog did not return to the ready window")
        self.assertEqual(desired.read_text(encoding="utf-8"), saved)
        self.quit()
        self.assert_handles_stopped()
        self.assertIsNone(self.health())

    def test_desktop_crash_contains_all_descendants_and_can_restart(self):
        self.launch()
        self.wait_ready()
        handles = self.capture_descendants()
        self.process.kill()
        self.process.wait(timeout=10)
        self.assert_handles_stopped(handles)
        self.wait_for(lambda: self.health() is None, "Server survived a forced desktop crash")
        # Restart also exercises recovery of the old desktop helper's journal.
        self.launch("restarted")
        self.wait_ready()
        self.capture_descendants()
        self.quit()
        self.assert_handles_stopped()

    def test_subscriptions_save_private_state_guard_and_recovery(self):
        self.launch()
        panel = self.wait_ready()
        first_tree = self.capture_descendants()
        desired = self.state / "ytdl-sub/desired-channels.txt"
        saved = "Saved Québec 漢字 = https://www.youtube.com/@saved-channel\n"
        desired.write_text(saved, encoding="utf-8")
        copies = self.base / "Editable copies"
        copies.mkdir(exist_ok=True)
        destination = copies / "subscriptions Québec 漢字.txt"
        self.save_subscriptions_copy(panel, destination, "subscriptions-saved")
        self.assertIn(saved.strip(), destination.read_text(encoding="utf-8"))
        self.assertEqual(desired.read_text(encoding="utf-8"), saved)

        # Restart with no subscriptions, keeping the test wholly offline. This
        # also covers the file action starting a stopped server before an error.
        desired.unlink()
        window_ui.click_button(panel, "Stop")
        self.wait_for(lambda: (self.capture / "stopped.png").exists() and self.health() is None,
                      "The server did not stop before the file-error recovery test", timeout=45)
        self.assert_handles_stopped(first_tree)
        dialog = self.open_subscriptions_dialog(panel)
        self.capture_descendants()
        protected = self.state / "ytdl-sub/channels.txt"
        original = protected.read_bytes()
        window_ui.set_file_name(dialog, protected)
        window_ui.capture_window(dialog, self.capture / "subscriptions-private-path-save-dialog.png")
        window_ui.click_button(dialog, "Save")

        def rejected_but_ready():
            controls = window_ui.children(panel)
            return (any("Ready" in item.title and "file not saved" in item.title for item in controls)
                    and any("Choose a folder such as Documents" in item.title for item in controls)
                    and all(any(item.title == title and item.enabled for item in controls)
                            for title in ("Stop", "Open Video Puller", "Subscriptions file…")))

        self.wait_for(rejected_but_ready, "A rejected private path did not keep healthy server controls available",
                      capture_name="subscriptions-private-path-failure")
        self.assertEqual(protected.read_bytes(), original, "The authoritative channels file was overwritten")
        self.assertFalse(any(item.title == "Replace subscriptions file?"
                             for item in window_ui.windows({self.process.pid})),
                         "Private paths must be rejected before asking to replace a file")
        self.assertEqual(self.health()["status"], "ok")
        self.assertFalse((self.capture / "error.png").exists(), "A file error was presented as server failure")
        window_ui.capture_window(panel, self.capture / "subscriptions-private-path-rejected.png")

        # A new file operation must work immediately after the inline error.
        desired.write_text(saved, encoding="utf-8")
        recovered = copies / "subscriptions recovered.txt"
        self.save_subscriptions_copy(panel, recovered, "subscriptions-recovered")
        self.assertEqual(recovered.read_bytes(), destination.read_bytes())
        self.assertEqual(protected.read_bytes(), original)
        self.quit()
        self.assert_handles_stopped()

    def test_overwrite_no_preserves_file_and_yes_replaces_saved_copy(self):
        self.launch()
        panel = self.wait_ready()
        self.capture_descendants()
        desired = self.state / "ytdl-sub/desired-channels.txt"
        desired.write_text("Saved Québec 漢字 = https://www.youtube.com/@saved-channel\n", encoding="utf-8")
        copies = self.base / "Editable copies"
        copies.mkdir(exist_ok=True)
        destination = copies / "confirm replacement Québec 漢字.txt"
        original = "Keep this existing editable copy unless I choose Yes.\n".encode("utf-8")
        destination.write_bytes(original)
        dialog = self.open_subscriptions_dialog(panel)
        confirmation = self.open_overwrite_confirmation(panel, dialog, destination, "overwrite-no")
        self.assertEqual(destination.read_bytes(), original, "Showing the prompt changed the existing file")
        window_ui.invoke_dialog_button(confirmation, "No")
        self.wait_for(lambda: not window_ui.exists(confirmation), "The No action did not dismiss the prompt",
                      timeout=10, capture_name="overwrite-no-dismissal-failure")
        self.wait_for(lambda: any(item.title == "Stop" and item.enabled for item in window_ui.children(panel)),
                      "Declining replacement did not restore the ready window", capture_name="overwrite-no-ready-failure")
        self.assertEqual(destination.read_bytes(), original, "Choosing No replaced the existing file")
        self.assertEqual(self.health()["status"], "ok")
        self.assertFalse(any(item.class_name.casefold() == "notepad"
                             for item in window_ui.windows(window_ui.descendants({self.process.pid}))),
                         "Choosing No must not open an editor")
        self.save_subscriptions_copy(panel, destination, "overwrite-yes", replace_existing=True)
        self.assertNotEqual(destination.read_bytes(), original)
        self.quit()
        self.assert_handles_stopped()

    def test_quit_cancels_overwrite_confirmation_without_writing(self):
        self.launch()
        panel = self.wait_ready()
        handles = self.capture_descendants()
        copies = self.base / "Editable copies"
        copies.mkdir(exist_ok=True)
        destination = copies / "keep existing Québec 漢字.txt"
        original = "Keep this existing editable copy unchanged. Québec 漢字\n".encode("utf-8")
        destination.write_bytes(original)
        dialog = self.open_subscriptions_dialog(panel)
        confirmation = self.open_overwrite_confirmation(panel, dialog, destination, "quit-overwrite")
        try:
            self.quit()
        except (AssertionError, subprocess.TimeoutExpired) as error:
            self.fail(str(error) + "\n" + self.capture_owned_windows("quit-overwrite-failure"))
        self.assertFalse(window_ui.exists(confirmation), "Quit left the overwrite prompt open")
        self.assertFalse(window_ui.exists(dialog), "Quit left the Save dialog open")
        self.assertEqual(destination.read_bytes(), original, "Quit confirmed an overwrite instead of canceling it")
        self.assert_handles_stopped(handles)
        self.assertIsNone(self.health())

    def test_foreign_health_endpoint_is_rejected_and_never_stopped(self):
        class ForeignApp(BaseHTTPRequestHandler):
            def do_GET(self):
                data = b'{"status":"ok","database":"connected"}'
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(data)))
                self.end_headers()
                self.wfile.write(data)

            def log_message(self, *_):
                pass

        foreign = ThreadingHTTPServer(("127.0.0.1", self.port), ForeignApp)
        thread = threading.Thread(target=foreign.serve_forever, daemon=True)
        thread.start()
        try:
            self.launch()
            self.wait_for(lambda: (self.capture / "error.png").exists(),
                          "A foreign app was accepted as this installation")
            self.assertFalse((self.capture / "ready.png").exists())
            self.assertIn("Another app is using", self.diagnostics())
            self.assertEqual(list((self.state / "run/server").glob("*.winjob")), [])
            self.quit()
            self.assertEqual(self.health(), {"status": "ok", "database": "connected"})
        finally:
            foreign.shutdown()
            foreign.server_close()
            thread.join(timeout=5)


if __name__ == "__main__":
    unittest.main()
