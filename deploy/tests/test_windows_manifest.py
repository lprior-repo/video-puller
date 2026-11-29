"""Cross-platform release lock checks, plus real PowerShell parser checks when available."""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest
from urllib.parse import urlparse

ROOT = Path(__file__).resolve().parents[2]
WINDOWS = ROOT / "deploy" / "windows"


class WindowsBuildInputsTest(unittest.TestCase):
    def test_every_runtime_download_has_immutable_version_and_sha256(self):
        lock = json.loads((WINDOWS / "dependencies.lock.json").read_text())
        self.assertEqual(lock["schema_version"], 1)
        self.assertEqual(set(lock["artifacts"]), {"erlang", "ytdl_sub", "yt_dlp", "deno", "ffmpeg"})
        for name, artifact in lock["artifacts"].items():
            with self.subTest(name=name):
                self.assertRegex(artifact["sha256"], r"^[0-9a-f]{64}$")
                url = urlparse(artifact["url"])
                self.assertEqual((url.scheme, url.netloc), ("https", "github.com"))
                self.assertIn("/releases/download/", url.path)
                self.assertNotRegex(url.path, r"/(latest|nightly)/")
                self.assertTrue(url.path.endswith((".zip", ".exe")))
        toolchain = (ROOT / "mise.toml").read_text()
        otp = re.search(r'^erlang = "([^"]+)"', toolchain, re.M).group(1)
        self.assertEqual(lock["artifacts"]["erlang"]["version"], otp)

    def test_channel_seed_contains_no_subscriptions(self):
        lines = (WINDOWS / "channels.txt").read_text().splitlines()
        self.assertFalse([line for line in lines if line.strip() and not line.lstrip().startswith("#")])

    def test_setup_compiler_and_jellyfin_use_pinned_official_downloads(self):
        lock = json.loads((WINDOWS / "setup-dependencies.lock.json").read_text())
        self.assertEqual(lock["schema_version"], 1)
        self.assertEqual(set(lock["artifacts"]), {"inno_setup", "jellyfin"})
        for artifact in lock["artifacts"].values():
            self.assertRegex(artifact["sha256"], r"^[0-9a-f]{64}$")
            self.assertNotIn("latest", artifact["url"])
            self.assertTrue(artifact["url"].endswith(".exe"))
        compiler = lock["artifacts"]["inno_setup"]
        self.assertEqual(compiler["url"], "https://github.com/jrsoftware/issrc/releases/download/is-" +
                         compiler["version"].replace(".", "_") + "/innosetup-" + compiler["version"] + "-x64.exe")
        jellyfin = lock["artifacts"]["jellyfin"]
        self.assertEqual(jellyfin["url"], "https://repo.jellyfin.org/files/server/windows/stable/v" +
                         jellyfin["version"] + "/amd64/jellyfin_" + jellyfin["version"] + "_windows-x64.exe")

    def test_powershell_scripts_parse_with_native_parser(self):
        powershell = shutil.which("powershell.exe") or shutil.which("pwsh")
        if not powershell:
            self.skipTest("PowerShell parser is not installed; the Windows CI job runs this gate")
        command = r"""
        $failed = $false
        Get-ChildItem -LiteralPath $env:VP_SCRIPT_DIR -Filter '*.ps1' | ForEach-Object {
            $tokens = $null
            $errors = $null
            [System.Management.Automation.Language.Parser]::ParseFile($_.FullName, [ref]$tokens, [ref]$errors) | Out-Null
            foreach ($error in $errors) { Write-Output ($_.Name + ': ' + $error.ToString()); $failed = $true }
        }
        if ($failed) { exit 1 }
        """
        env = dict(os.environ, VP_SCRIPT_DIR=str(WINDOWS))
        result = subprocess.run([powershell, "-NoProfile", "-NonInteractive", "-Command", command],
                                env=env, text=True, capture_output=True, timeout=60)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_json_writer_updates_existing_installation_record(self):
        powershell = shutil.which("powershell.exe") or shutil.which("pwsh")
        if not powershell:
            self.skipTest("PowerShell is not installed; the Windows CI job runs this gate")
        with tempfile.TemporaryDirectory(prefix="vp json replacement ") as directory:
            path = Path(directory) / "record Qu\u00e9bec.json"
            command = r"""
            . $env:VP_COMMON_SCRIPT
            Write-VpJson $env:VP_JSON_TEST_PATH @{value = 'first'}
            Write-VpJson $env:VP_JSON_TEST_PATH @{value = 'second'}
            """
            env = dict(os.environ, VP_COMMON_SCRIPT=str(WINDOWS / "common.ps1"), VP_JSON_TEST_PATH=str(path))
            result = subprocess.run([powershell, "-NoProfile", "-NonInteractive", "-Command", command],
                                    env=env, text=True, capture_output=True, timeout=60)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(json.loads(path.read_text(encoding="utf-8")), {"value": "second"})
            self.assertEqual(list(Path(directory).iterdir()), [path])


if __name__ == "__main__":
    unittest.main()
