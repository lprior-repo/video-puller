"""Real Windows-package acceptance test; no YouTube access or browser credentials.

Runs the shipped OTP/SQLite/application after installation into paths with spaces
and Unicode, exercises settings persistence through the HTTP API, checks loopback
binding and locked startup, and proves uninstall preserves the archive and state.
"""
from contextlib import closing
import hashlib
import json
import os
from pathlib import Path
import re
import socket
import sqlite3
import subprocess
import tempfile
import time
import unittest
import urllib.error
import urllib.parse
import urllib.request


def published_snapshot_databases(backup_root):
    """Discover only atomically published daily snapshots, never staging files."""
    snapshots = []
    for database in backup_root.glob("*/database.sqlite"):
        folder = database.parent
        if not re.fullmatch(r"\d{4}-\d{2}-\d{2}", folder.name):
            continue
        try:
            if (folder / ".state-backup-marker").read_bytes() == b"complete\n" and database.is_file():
                snapshots.append(database)
        except FileNotFoundError:
            # A concurrent daily prune can remove an older published snapshot.
            continue
    return sorted(snapshots)


def backup_manifest(backup_root):
    """Compare every backup file across uninstall after the runtime has stopped."""
    return {path.relative_to(backup_root).as_posix(): hashlib.sha256(path.read_bytes()).hexdigest()
            for path in backup_root.rglob("*") if path.is_file()}


class SnapshotDiscoveryTests(unittest.TestCase):
    def test_snapshot_is_not_visible_until_its_directory_is_published(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            stage = root / "2026-11-29.partial"
            stage.mkdir()
            (stage / "database.sqlite").write_bytes(b"snapshot fixture")
            marker = stage / ".state-backup-marker"
            marker.write_bytes(b"staging\n")
            self.assertEqual(published_snapshot_databases(root), [])
            # Production marks complete before the atomic directory rename.
            # Neither that window nor the earlier SQLite write is publication.
            marker.write_bytes(b"complete\n")
            self.assertEqual(published_snapshot_databases(root), [])
            final = root / "2026-11-29"
            stage.rename(final)
            self.assertEqual(published_snapshot_databases(root), [final / "database.sqlite"])


@unittest.skipUnless(os.name == "nt" and os.environ.get("VIDEO_PULLER_WINDOWS_PACKAGE"),
                     "Requires the real built Windows package")
class WindowsPackageRuntimeTest(unittest.TestCase):
    def setUp(self):
        self.package = Path(os.environ["VIDEO_PULLER_WINDOWS_PACKAGE"]).resolve()
        self.temporary = tempfile.TemporaryDirectory(prefix="VP acceptance ")
        self.base = Path(self.temporary.name)
        self.install = self.base / "User Name" / "VideoPuller"
        self.media = self.base / "Media Qu\u00e9bec"
        self.state = self.install / "state"
        self.shell = str(Path(os.environ["WINDIR"]) / "System32/WindowsPowerShell/v1.0/powershell.exe")
        with socket.socket() as listener:
            listener.bind(("127.0.0.1", 0))
            self.port = listener.getsockname()[1]
        self.url = f"http://127.0.0.1:{self.port}"
        self.process = None
        self.log = open(self.base / "launcher.log", "w", encoding="utf-8")

    def ps(self, script, *args, check=True, timeout=120):
        result = subprocess.run([self.shell, "-NoLogo", "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                                 "-File", str(script), *map(str, args)], capture_output=True, text=True, timeout=timeout)
        if check:
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return result

    def start(self):
        self.process = subprocess.Popen([self.shell, "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                                         "-File", str(self.install / "VideoPuller.ps1")],
                                        stdout=self.log, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL)
        deadline = time.monotonic() + 60
        while time.monotonic() < deadline:
            if self.process.poll() is not None:
                self.log.flush()
                self.fail("Launcher stopped early:\n" + (self.base / "launcher.log").read_text(errors="replace"))
            try:
                with urllib.request.urlopen(self.url + "/health", timeout=2) as response:
                    health = json.load(response)
                self.assertEqual(health["status"], "ok")
                self.assertEqual(health["database"], "connected")
                self.assertFalse(health["auto_download_enabled"])
                return
            except (OSError, urllib.error.URLError):
                time.sleep(0.2)
        self.log.flush()
        self.fail("No healthy server:\n" + (self.base / "launcher.log").read_text(errors="replace"))

    def stop(self):
        if self.process is not None:
            self.ps(self.install / "VideoPuller.ps1", "-Command", "stop")
            self.process.wait(timeout=25)
            self.process = None

    def tearDown(self):
        try:
            self.stop()
        finally:
            self.log.close()
            self.temporary.cleanup()

    def test_full_native_lifecycle(self):
        self.ps(self.package / "install.ps1", "-InstallRoot", self.install, "-MediaDirectory", self.media,
                "-Port", self.port, "-MinFreeGB", 1)
        config_path = self.state / "windows-config.json"
        config = json.loads(config_path.read_text(encoding="utf-8"))
        # The Windows temp root can use an 8.3 alias while the installer records
        # its long path; compare the actual directory without losing Unicode.
        self.assertTrue(os.path.samefile(config["media_directory"], self.media))
        self.assertFalse(config["subscription_backfill"])
        self.assertFalse(config["jellyfin"]["delete_watched"])
        channels = self.state / "ytdl-sub/channels.txt"
        self.assertFalse([s for s in channels.read_text().splitlines() if s.strip() and not s.startswith("#")])
        record = json.loads((self.install / "installation.json").read_text(encoding="utf-8"))
        release = self.install / "releases" / record["release_id"]
        platform = release / "shipment/video_puller/priv/windows/vp-platform.exe"
        free = subprocess.check_output([str(platform), "free-space", str(self.media)], text=True, timeout=10)
        self.assertGreater(int(free), 0)
        volume = subprocess.check_output([str(platform), "volume-id", str(self.media)], text=True, timeout=10)
        self.assertIn("Volume{", volume)
        ledger = self.state / "ledger Qu\u00e9bec" / "completed.txt"
        subprocess.run([str(platform), "prepare-ledger", str(ledger)], check=True, timeout=10)
        ledger.write_text("youtube local-smoke\n", encoding="utf-8")
        subprocess.run([str(platform), "sync-file", str(ledger)], check=True, timeout=10)
        self.assertEqual(ledger.read_text(encoding="utf-8"), "youtube local-smoke\n")
        stage = self.install / "publish stage Qu\u00e9bec"
        published = self.install / "publish final Qu\u00e9bec"
        stage.mkdir()
        (stage / "archive.txt").write_text("snapshot contents", encoding="utf-8")
        subprocess.run([str(platform), "sync-file", str(stage / "archive.txt")], check=True, timeout=10)
        subprocess.run([str(platform), "publish-directory", str(stage), str(published)], check=True, timeout=10)
        self.assertEqual((published / "archive.txt").read_text(), "snapshot contents")
        self.assertFalse(stage.exists())
        stage.mkdir()
        duplicate_publish = subprocess.run([str(platform), "publish-directory", str(stage), str(published)],
                                           capture_output=True, timeout=10)
        self.assertNotEqual(duplicate_publish.returncode, 0)
        self.assertTrue(stage.is_dir())
        # Tool checks use the relocated bundled binaries, not the CI runner's PATH.
        for executable, option in [("ytdl-sub.exe", "--help"), ("yt-dlp.exe", "--version"),
                                   ("ffmpeg.exe", "-version"), ("ffprobe.exe", "-version"), ("deno.exe", "--version")]:
            result = subprocess.run([str(release / "tools" / executable), option], cwd=self.state,
                                    capture_output=True, text=True, timeout=30)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        clip_dir = self.media / "library/Smoke Channel/Season 2026"
        clip_dir.mkdir(parents=True)
        clip = clip_dir / "s2026.e112801 - Local Clip.mp4"
        subprocess.run([str(release / "tools/ffmpeg.exe"), "-nostdin", "-hide_banner", "-loglevel", "error",
                        "-f", "lavfi", "-i", "color=c=black:s=160x90:r=1", "-t", "1", "-c:v", "libx264",
                        "-pix_fmt", "yuv420p", "-an", str(clip)], check=True, timeout=30)
        clip.with_suffix(".info.json").write_text(json.dumps({"id": "vp-windows-local-smoke",
            "channel_id": "UC_LOCAL_TEST", "channel": "Smoke Channel", "title": "Local Clip"}), encoding="utf-8")
        self.start()
        backup_root = self.install / "backups"
        backup_deadline = time.monotonic() + 20
        snapshots = []
        while time.monotonic() < backup_deadline:
            snapshots = published_snapshot_databases(backup_root)
            if snapshots:
                break
            time.sleep(0.2)
        self.assertTrue(snapshots, "The real application's native state snapshot was not published")
        for snapshot in snapshots:
            with closing(sqlite3.connect(snapshot)) as connection:
                self.assertEqual(connection.execute("PRAGMA quick_check").fetchone(), ("ok",))
                self.assertGreater(connection.execute("SELECT count(*) FROM schema_migrations").fetchone()[0], 0)
        # A duplicate launcher and an in-place update must fail without disturbing the first process.
        duplicate = self.ps(self.install / "VideoPuller.ps1", check=False, timeout=20)
        self.assertNotEqual(duplicate.returncode, 0)
        upgrade = self.ps(self.package / "install.ps1", "-InstallRoot", self.install, check=False)
        self.assertNotEqual(upgrade.returncode, 0)
        net = subprocess.run([self.shell, "-NoProfile", "-Command",
            f"Get-NetTCPConnection -State Listen -LocalPort {self.port} | Select-Object -ExpandProperty LocalAddress"],
            capture_output=True, text=True, check=True, timeout=30)
        self.assertEqual(set(net.stdout.split()), {"127.0.0.1"})
        data = urllib.parse.urlencode({"poll_interval_minutes": "73", "workers": "1", "days": "14",
                                     "skip_restricted": "1"}).encode()
        request = urllib.request.Request(self.url + "/subscriptions/settings", data=data,
                                         headers={"Content-Type": "application/x-www-form-urlencoded", "Origin": self.url})
        with urllib.request.urlopen(request, timeout=15) as response:
            self.assertEqual(response.status, 200)
        self.stop()
        database = self.state / "video_eater.db"
        with closing(sqlite3.connect(database)) as connection:
            self.assertEqual(connection.execute("PRAGMA quick_check").fetchone(), ("ok",))
            self.assertEqual(connection.execute("SELECT poll_interval_minutes FROM subscription_config WHERE id=1").fetchone(), (73,))
            migrations = connection.execute("SELECT count(*) FROM schema_migrations").fetchone()[0]
            self.assertGreater(migrations, 0)
        self.start()
        self.stop()
        with closing(sqlite3.connect(database)) as connection:
            self.assertEqual(connection.execute("SELECT poll_interval_minutes FROM subscription_config WHERE id=1").fetchone(), (73,))
            self.assertEqual(connection.execute("SELECT count(*) FROM schema_migrations").fetchone()[0], migrations)
        # Empty-channel startup must neither retire nor delete pre-existing library media.
        self.assertTrue(clip.is_file())
        # Retention belongs to the running application. Uninstall must preserve
        # all backup files that exist at its own boundary, including archives and
        # markers, without relying on an earlier startup's directory inventory.
        self.assertTrue(published_snapshot_databases(backup_root),
                        "No completed state snapshot remains before uninstall")
        backups_before_uninstall = backup_manifest(backup_root)
        self.ps(self.package / "uninstall.ps1", "-InstallRoot", self.install)
        self.assertTrue(database.is_file())
        self.assertTrue(config_path.is_file())
        self.assertTrue(channels.is_file())
        self.assertTrue(clip.is_file())
        self.assertEqual(backup_manifest(backup_root), backups_before_uninstall,
                         "Uninstall changed or removed retained backup files")
        self.assertFalse((self.install / "releases").exists())
        self.ps(self.package / "install.ps1", "-InstallRoot", self.install)
        self.assertEqual(json.loads(config_path.read_text(encoding="utf-8"))["secret_key"], config["secret_key"])
        self.start()
        self.stop()

    def test_rejects_media_inside_private_state(self):
        result = self.ps(self.package / "install.ps1", "-InstallRoot", self.install,
                         "-MediaDirectory", self.state / "library", check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((self.install / "installation.json").exists())


if __name__ == "__main__":
    unittest.main()
