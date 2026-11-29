"""Publish verified Windows setup assets without moving tags or replacing assets.

Runs only in the workflow's successful, push-only publication job. GitHub CLI
handles credentials and authenticated asset redirects; this script never prints
tokens or uses a shell to interpolate release data.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile


def gh(*arguments, data=None, missing_ok=False):
    result = subprocess.run(["gh", *arguments], input=data, text=True,
                            capture_output=True, timeout=300)
    if result.returncode:
        if missing_ok and "(HTTP 404)" in result.stderr:
            return None
        raise RuntimeError(result.stderr.strip() or "GitHub CLI request failed")
    return result.stdout


def api(endpoint, payload=None, missing_ok=False):
    arguments = ["api", endpoint]
    if payload is not None:
        arguments.extend(["--method", "POST", "--input", "-"])
    output = gh(*arguments, data=json.dumps(payload) if payload is not None else None,
                missing_ok=missing_ok)
    return None if output is None else json.loads(output)


def sha256(path):
    with path.open("rb") as file:
        return hashlib.file_digest(file, "sha256").hexdigest()


def tag_commit(repository, tag):
    reference = api(f"repos/{repository}/git/ref/tags/{tag}", missing_ok=True)
    if reference is None:
        return None
    target = reference["object"]
    for _ in range(8):
        if target["type"] == "commit":
            return target["sha"]
        if target["type"] != "tag":
            break
        target = api(f"repos/{repository}/git/tags/{target['sha']}")["object"]
    raise RuntimeError("The release tag does not resolve to a commit")


def publish(repository, commit, directory):
    if not re.fullmatch(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", repository):
        raise ValueError("Invalid GitHub repository")
    if not re.fullmatch(r"[0-9a-f]{40}", commit):
        raise ValueError("An exact source commit is required")
    names = {"VideoPuller-Setup.exe", "VideoPuller-Setup.exe.sha256"}
    if {path.name for path in directory.iterdir()} != names:
        raise ValueError("The verified setup artifact must contain exactly the EXE and its checksum")
    setup = directory / "VideoPuller-Setup.exe"
    checksum = directory / "VideoPuller-Setup.exe.sha256"
    if checksum.read_text(encoding="utf-8").strip() != f"{sha256(setup)}  {setup.name}":
        raise ValueError("Setup checksum does not match the tested artifact")
    tag = "windows-" + commit[:12]
    target = tag_commit(repository, tag)
    if target is None:
        api(f"repos/{repository}/git/refs", {"ref": f"refs/tags/{tag}", "sha": commit})
        target = tag_commit(repository, tag)
    if target != commit:
        raise RuntimeError("Refusing to move or reuse a Windows release tag for a different commit")
    release = api(f"repos/{repository}/releases/tags/{tag}", missing_ok=True)
    if release is None:
        release = api(f"repos/{repository}/releases", {
            "tag_name": tag, "target_commitish": commit,
            "name": "Video Puller for Windows", "prerelease": True, "draft": True,
            "body": (
                "## Install\n\nDownload **VideoPuller-Setup.exe** below and open it. "
                "Choose your video folder, optionally install Jellyfin using its official wizard, "
                "and click **Open Video Puller** when setup finishes.\n\n"
                "Setup keeps your existing channels, history, settings, and media on updates and uninstall. "
                "The application installer is not code-signed.\n\n"
                f"[Setup guide](https://github.com/{repository}/blob/{commit}/docs/WINDOWS.md) · "
                f"[Source commit](https://github.com/{repository}/commit/{commit})\n\n"
                f"Source commit: `{commit}`\n"
            ),
        })
    if release["tag_name"] != tag or not release["prerelease"]:
        raise RuntimeError("An existing release does not match this immutable Windows preview")
    existing = {asset["name"]: asset for asset in release["assets"]}
    for name in sorted(names):
        local = directory / name
        if name in existing:
            with tempfile.TemporaryDirectory(prefix="vp-existing-release-") as temporary:
                gh("release", "download", tag, "--repo", repository,
                   "--pattern", name, "--dir", temporary)
                if sha256(Path(temporary) / name) != sha256(local):
                    raise RuntimeError(f"Refusing to replace existing release asset: {name}")
            print(f"Verified existing asset: {name}")
        else:
            if not release["draft"]:
                raise RuntimeError(f"Published release is missing an asset; refusing to modify it: {name}")
            gh("release", "upload", tag, str(local), "--repo", repository)
            print(f"Published asset: {name}")
    if release["draft"]:
        completed = api(f"repos/{repository}/releases/{release['id']}")
        assets = {asset["name"]: asset for asset in completed["assets"]}
        for name in names:
            if name not in assets or assets[name].get("digest") != "sha256:" + sha256(directory / name):
                raise RuntimeError(f"Release asset verification failed; the release remains a draft: {name}")
        gh("release", "edit", tag, "--repo", repository, "--draft=false")
    print(f"https://github.com/{repository}/releases/download/{tag}/VideoPuller-Setup.exe")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("artifact_directory", type=Path)
    arguments = parser.parse_args()
    publish(os.environ["GITHUB_REPOSITORY"], os.environ["GITHUB_SHA"], arguments.artifact_directory)
