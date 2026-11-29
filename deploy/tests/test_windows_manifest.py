"""Cross-platform release lock checks, plus real PowerShell parser checks when available."""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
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


if __name__ == "__main__":
    unittest.main()
