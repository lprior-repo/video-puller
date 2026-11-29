"""Local subprocess fixtures; never contacts YouTube or another service."""

import json
import os
from pathlib import Path
import subprocess
import sys
import time


def wait_for(path):
    deadline = time.monotonic() + 15
    while not path.exists():
        if time.monotonic() >= deadline:
            raise RuntimeError("fixture child did not become ready")
        time.sleep(0.02)


mode = sys.argv[1]
if mode == "echo":
    print(json.dumps(sys.argv[2:], ensure_ascii=False), flush=True)
elif mode == "exit-after-close":
    os.close(1)
    os.close(2)
    time.sleep(0.2)
    sys.exit(7)
elif mode in ("tree", "middle", "leaf"):
    directory = Path(sys.argv[2])
    (directory / (mode + ".pid")).write_text(str(os.getpid()), encoding="ascii")
    if mode != "leaf":
        child_mode = "middle" if mode == "tree" else "leaf"
        subprocess.Popen([sys.executable, __file__, child_mode, str(directory)])
        wait_for(directory / "leaf.pid")
    if mode == "tree":
        print("ready", flush=True)
    while True:
        time.sleep(1)
elif mode == "owner":
    helper, state, directory = sys.argv[2:5]
    process = subprocess.Popen(
        [helper, "run", "--owner", str(os.getpid()), "--state", state,
         "--quiet-ready", "--", sys.executable, __file__, "tree", directory],
        stdin=subprocess.PIPE,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    (Path(directory) / "host.pid").write_text(str(process.pid), encoding="ascii")
    process.wait()
elif mode == "sleep":
    time.sleep(60)
else:
    raise RuntimeError("unknown fixture mode")
