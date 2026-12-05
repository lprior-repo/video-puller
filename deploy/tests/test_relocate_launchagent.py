from pathlib import Path
import plistlib
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "macos"))
import relocate_launchagent as relocate


class RelocationTests(unittest.TestCase):
    def setUp(self):
        self.old = Path("/Volumes/Old SSD/YouTube")
        self.volume = Path("/Volumes/New 18 TB")
        self.new = self.volume / "YouTube"
        self.config = {
            "StandardOutPath": str(self.old / "logs/puller.log"),
            "StandardErrorPath": "/Users/example/puller.log",
            "EnvironmentVariables": {
                "DATA_DIR": str(self.old),
                "DB_PATH": str(self.old / "video_eater.db"),
                "OUTPUT_DIR": str(self.old / "downloads"),
                "TMPDIR": str(self.old / "tmp"),
                "XDG_CACHE_HOME": str(self.old / "cache"),
                "SUBSCRIPTION_BACKFILL": "false",
                "STORAGE_VOLUME_UUID": "old-drive",
                "YOUTUBE_COOKIE_FILE": "/Users/example/private-session",
            },
        }

    def test_retargets_only_storage_settings(self):
        result = relocate.relocated_config(self.config, self.volume, "new-drive", self.new, 20)
        env = result["EnvironmentVariables"]
        self.assertEqual(env["DATA_DIR"], str(self.new))
        self.assertEqual(env["DB_PATH"], str(self.new / "video_eater.db"))
        self.assertEqual(env["OUTPUT_DIR"], str(self.new / "downloads"))
        self.assertEqual(env["TMPDIR"], str(self.new / "tmp"))
        self.assertEqual(env["XDG_CACHE_HOME"], str(self.new / "cache"))
        self.assertEqual(env["STORAGE_VOLUME"], str(self.volume))
        self.assertEqual(env["STORAGE_VOLUME_UUID"], "new-drive")
        self.assertEqual(env["MIN_FREE_GB"], "20")
        self.assertEqual(env["SUBSCRIPTION_BACKFILL"], "false")
        self.assertEqual(env["YOUTUBE_COOKIE_FILE"], "/Users/example/private-session")
        self.assertEqual(result["StandardOutPath"], str(self.new / "logs/puller.log"))
        self.assertEqual(result["StandardErrorPath"], "/Users/example/puller.log")
        self.assertEqual(self.config["EnvironmentVariables"]["DATA_DIR"], str(self.old))

    def test_rejects_path_outside_storage_root(self):
        self.config["EnvironmentVariables"]["DB_PATH"] = "/Volumes/Other/video_eater.db"
        with self.assertRaisesRegex(ValueError, "DB_PATH"):
            relocate.relocated_config(self.config, self.volume, "new-drive", self.new, 20)

    def test_failed_health_restores_plist_and_original_unloaded_state(self):
        with tempfile.TemporaryDirectory() as directory:
            agent = Path(directory) / "agent.plist"
            backup = Path(directory) / "backup.plist"
            original = plistlib.dumps(self.config)
            agent.write_bytes(original)
            new_config = relocate.relocated_config(self.config, self.volume, "new-drive", self.new, 20)
            installs = []
            def start(_):
                installs.append("started")
            def stop(_):
                installs.append("stopped")
            def failed_health(_):
                raise RuntimeError("unhealthy")
            with patch.object(relocate, "state", side_effect=["", "running", ""]):
                with self.assertRaisesRegex(RuntimeError, "unhealthy"):
                    relocate.activate({"agent": agent}, new_config, backup,
                                      start=start, stop=stop, health_check=failed_health)
            self.assertEqual(agent.read_bytes(), original)
            self.assertEqual(backup.read_bytes(), original)
            self.assertEqual(backup.stat().st_mode & 0o777, 0o600)
            self.assertEqual(installs, ["started", "stopped"])


if __name__ == "__main__":
    unittest.main()
