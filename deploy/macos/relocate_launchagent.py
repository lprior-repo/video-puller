#!/usr/bin/env python3
"""Retarget an existing macOS LaunchAgent after an offline storage copy."""
import argparse
from contextlib import closing
from copy import deepcopy
from functools import partial
import fcntl
import os
from pathlib import Path
import plistlib
import re
import sqlite3
import stat
import subprocess
import tempfile
import urllib.request

from redeploy import start_service, stop_service
from redeploy_checks import read_installation, verify_storage, wait_health


def relocated_config(config, volume, volume_uuid, data_dir, reserve_gib):
    result = deepcopy(config)
    env = result["EnvironmentVariables"]
    old_root = Path(env["DATA_DIR"])
    if not old_root.is_absolute() or old_root == data_dir:
        raise ValueError("The old and new data directories must be distinct absolute paths")
    if not data_dir.is_relative_to(volume) or data_dir == volume:
        raise ValueError("The new data directory must be inside the mounted volume")
    if reserve_gib < 1 or not volume_uuid:
        raise ValueError("A positive reserve and the mounted volume UUID are required")

    for key in ("DB_PATH", "OUTPUT_DIR", "TMPDIR", "XDG_CACHE_HOME"):
        if not env.get(key):
            continue
        path = Path(env[key])
        if not path.is_absolute() or not path.is_relative_to(old_root) or ".." in path.parts:
            raise ValueError(f"{key} must be inside the old data directory")
        env[key] = str(data_dir / path.relative_to(old_root))
    env.update(DATA_DIR=str(data_dir), STORAGE_VOLUME=str(volume),
               STORAGE_VOLUME_UUID=volume_uuid, MIN_FREE_GB=str(reserve_gib))
    for key in ("StandardOutPath", "StandardErrorPath"):
        if result.get(key) and Path(result[key]).is_relative_to(old_root):
            result[key] = str(data_dir / Path(result[key]).relative_to(old_root))
    return result


def atomic_write(path, contents):
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=f".{path.name}.", delete=False) as file:
        temp = Path(file.name)
        try:
            os.fchmod(file.fileno(), stat.S_IMODE(path.stat().st_mode))
            file.write(contents)
            file.flush()
            os.fsync(file.fileno())
            os.replace(temp, path)
        finally:
            temp.unlink(missing_ok=True)


def state(installation):
    result = subprocess.run(["launchctl", "print", installation["target"]],
                            capture_output=True, text=True, timeout=10)
    return result.stdout if result.returncode == 0 else ""


def ensure_idle(env):
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    url = f"http://127.0.0.1:{env.get('PORT', '8080')}/subscriptions"
    with opener.open(url, timeout=5) as response:
        page = response.read()
    expected = (b"Automatic downloads are enabled", b"Automatic downloads are paused")
    if b"Subscription downloads are running" in page or not any(text in page for text in expected):
        raise RuntimeError("Wait for the current poll to finish or unload Video Puller first")
    db = Path(env["DB_PATH"])
    with closing(sqlite3.connect(db.as_uri() + "?mode=ro", uri=True)) as connection:
        active = connection.execute(
            "SELECT count(*) FROM video_jobs WHERE status IN ('pending', 'downloading')"
        ).fetchone()[0]
    if active:
        raise RuntimeError("Wait for manual download jobs to finish")


def check_database(env):
    path = Path(env["DB_PATH"])
    data = Path(env["DATA_DIR"])
    for key in ("DB_PATH", "OUTPUT_DIR", "TMPDIR", "XDG_CACHE_HOME"):
        if value := env.get(key):
            location = Path(value)
            if location.resolve() != location or not location.is_relative_to(data):
                raise RuntimeError(f"{key} resolves outside the intended storage layout")
    if not path.is_file() or path.stat().st_dev != data.stat().st_dev:
        raise RuntimeError("The copied database must be a regular file on the destination volume")
    with closing(sqlite3.connect(path.as_uri() + "?mode=ro", uri=True)) as db:
        if db.execute("PRAGMA quick_check").fetchall() != [("ok",)]:
            raise RuntimeError("Copied database failed SQLite quick_check")
        db.execute("SELECT enabled FROM subscription_config").fetchall()


def activate(installation, config, backup, start=start_service, stop=stop_service,
             health_check=wait_health):
    agent = installation["agent"]
    env = config["EnvironmentVariables"]
    original = agent.read_bytes()
    if env == plistlib.loads(original)["EnvironmentVariables"]:
        raise RuntimeError("LaunchAgent already uses these settings")
    updated = plistlib.dumps(config, sort_keys=False)
    before = state(installation)
    if before:
        ensure_idle(installation["env"])
    with os.fdopen(os.open(backup, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600), "wb") as out:
        out.write(original)
        out.flush()
        os.fsync(out.fileno())

    try:
        if before:
            stop(installation)
        if agent.read_bytes() != original:
            raise RuntimeError("LaunchAgent was edited concurrently")
        atomic_write(agent, updated)
        start(installation)
        health = health_check(env)
        live = state(installation)
        for key in ("DATA_DIR", "DB_PATH", "STORAGE_VOLUME", "MIN_FREE_GB"):
            if not re.search(rf"^\s*{key} => {re.escape(env[key])}$", live, re.MULTILINE):
                raise RuntimeError(f"launchd did not load the new {key}")
        return health
    except BaseException:
        if agent.read_bytes() == updated:
            if state(installation):
                stop(installation)
            atomic_write(agent, original)
        if before and not state(installation):
            start(installation)
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--agent", type=Path,
                        default=Path.home() / "Library/LaunchAgents/local.video-puller.plist")
    parser.add_argument("--volume", required=True, type=Path)
    parser.add_argument("--data-dir", required=True, type=Path)
    parser.add_argument("--backup", required=True, type=Path, help="New file for the original plist")
    parser.add_argument("--reserve-gib", type=int, help="Defaults to the current LaunchAgent reserve")
    args = parser.parse_args()
    volume = args.volume.resolve(strict=True)
    data = args.data_dir.resolve(strict=True)
    disk = plistlib.loads(subprocess.check_output(["diskutil", "info", "-plist", str(volume)]))
    if disk.get("MountPoint") != str(volume) or data.stat().st_dev != volume.stat().st_dev:
        raise RuntimeError("Destination is not on the requested mounted volume")
    installation = read_installation(args.agent)
    with (installation["app"] / "deployments/.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        original = plistlib.loads(installation["agent"].read_bytes())
        reserve = (args.reserve_gib if args.reserve_gib is not None
                   else int(original["EnvironmentVariables"].get("MIN_FREE_GB", "50")))
        config = relocated_config(original, volume, disk.get("VolumeUUID"), data, reserve)
        verify_storage(config["EnvironmentVariables"])
        check_database(config["EnvironmentVariables"])
        health = activate(installation, config, args.backup,
                          health_check=partial(wait_health, timeout=120))
    print(f"Video Puller running from {data} with a {reserve} GiB reserve")
    print(f"Health: {health['status']}; database: {health['database']}; scheduler: {health['scheduler']}")


if __name__ == "__main__":
    main()
