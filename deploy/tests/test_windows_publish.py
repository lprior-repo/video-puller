"""Release publication must recover drafts without replacing published assets."""
import hashlib
import importlib.util
from pathlib import Path
import tempfile
import unittest
from unittest import mock

SOURCE = Path(__file__).resolve().parents[1] / "windows/publish_release.py"
SPEC = importlib.util.spec_from_file_location("vp_windows_release", SOURCE)
publisher = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(publisher)


class WindowsReleaseTest(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.directory = Path(self.temporary.name)
        self.exe = self.directory / "VideoPuller-Setup.exe"
        self.exe.write_bytes(b"tested setup executable")
        self.digest = hashlib.sha256(self.exe.read_bytes()).hexdigest()
        (self.directory / "VideoPuller-Setup.exe.sha256").write_text(f"{self.digest}  VideoPuller-Setup.exe\n")
        self.sha = "a" * 40
        self.tag = "windows-" + self.sha[:12]
        self.assets = {self.exe.name: self.exe.read_bytes()}
        self.release = {"id": 42, "tag_name": self.tag, "draft": True, "prerelease": True}
        self.commands = []

    def tearDown(self):
        self.temporary.cleanup()

    def metadata(self):
        return dict(self.release, assets=[{"name": name, "digest": "sha256:" + hashlib.sha256(data).hexdigest()}
                                          for name, data in self.assets.items()])

    def api(self, endpoint, payload=None, missing_ok=False):
        self.assertIsNone(payload, "Recovery must not recreate or move the existing tag/release")
        if "/git/ref/tags/" in endpoint:
            return {"object": {"type": "commit", "sha": self.sha}}
        return self.metadata()

    def gh(self, *arguments, **kwargs):
        self.commands.append(arguments)
        if arguments[:2] == ("release", "download"):
            name = arguments[arguments.index("--pattern") + 1]
            directory = Path(arguments[arguments.index("--dir") + 1])
            (directory / name).write_bytes(self.assets[name])
        elif arguments[:2] == ("release", "upload"):
            path = Path(arguments[3])
            self.assertNotIn(path.name, self.assets, "Existing assets must never be uploaded again")
            self.assets[path.name] = path.read_bytes()
        elif arguments[:2] == ("release", "edit"):
            self.assertEqual(set(self.assets), {self.exe.name, self.exe.name + ".sha256"})
            self.assertIn("--draft=false", arguments)
            self.release["draft"] = False
        else:
            self.fail(f"Unexpected command: {arguments}")
        return ""

    def test_partial_draft_recovers_then_publishes_only_after_both_verified_assets(self):
        with mock.patch.object(publisher, "api", side_effect=self.api), mock.patch.object(publisher, "gh", side_effect=self.gh):
            publisher.publish("owner/project", self.sha, self.directory)
        self.assertFalse(self.release["draft"])
        self.assertEqual([command[:2] for command in self.commands],
                         [("release", "download"), ("release", "upload"), ("release", "edit")])

    def test_published_release_with_missing_asset_is_not_modified(self):
        self.release["draft"] = False
        with mock.patch.object(publisher, "api", side_effect=self.api), mock.patch.object(publisher, "gh", side_effect=self.gh):
            with self.assertRaisesRegex(RuntimeError, "refusing to modify"):
                publisher.publish("owner/project", self.sha, self.directory)
        self.assertTrue(all(command[:2] == ("release", "download") for command in self.commands))

    def test_existing_asset_with_different_bytes_is_not_replaced(self):
        self.assets[self.exe.name] = b"different setup"
        with mock.patch.object(publisher, "api", side_effect=self.api), mock.patch.object(publisher, "gh", side_effect=self.gh):
            with self.assertRaisesRegex(RuntimeError, "Refusing to replace"):
                publisher.publish("owner/project", self.sha, self.directory)
        self.assertTrue(self.release["draft"])
        self.assertEqual(len(self.commands), 1)

    def test_existing_tag_for_another_commit_is_not_moved(self):
        with mock.patch.object(publisher, "tag_commit", return_value="b" * 40), mock.patch.object(publisher, "api") as api_call:
            with self.assertRaisesRegex(RuntimeError, "different commit"):
                publisher.publish("owner/project", self.sha, self.directory)
        api_call.assert_not_called()

    def test_modified_artifact_fails_before_any_github_action(self):
        self.exe.write_bytes(b"changed after tests")
        with mock.patch.object(publisher, "api") as api_call:
            with self.assertRaisesRegex(ValueError, "checksum"):
                publisher.publish("owner/project", self.sha, self.directory)
        api_call.assert_not_called()


if __name__ == "__main__":
    unittest.main()
