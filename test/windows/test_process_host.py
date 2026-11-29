"""Windows lifecycle tests for the native process host and Erlang port adapter.

Run after compiling priv/windows/ProcessHost.cs and setting
VIDEO_PULLER_PROCESS_HELPER. These tests exercise actual Windows Job Objects;
they deliberately skip on other operating systems rather than simulating them.
"""

import ctypes
import json
import os
from pathlib import Path
import queue
import shutil
import struct
import subprocess
import sys
import tempfile
import threading
import time
import unittest


HERE = Path(__file__).resolve().parent
FIXTURE = HERE / "process_fixture.py"
REPOSITORY = HERE.parent.parent


@unittest.skipUnless(os.name == "nt", "requires real Windows Job Objects")
class ProcessHostTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.helper = os.environ.get("VIDEO_PULLER_PROCESS_HELPER", "")
        if not Path(cls.helper).is_file():
            raise RuntimeError("compile ProcessHost.cs and set VIDEO_PULLER_PROCESS_HELPER")
        cls.kernel = ctypes.WinDLL("kernel32", use_last_error=True)
        cls.kernel.OpenProcess.argtypes = [ctypes.c_ulong, ctypes.c_bool, ctypes.c_ulong]
        cls.kernel.OpenProcess.restype = ctypes.c_void_p
        cls.kernel.WaitForSingleObject.argtypes = [ctypes.c_void_p, ctypes.c_ulong]
        cls.kernel.WaitForSingleObject.restype = ctypes.c_ulong
        cls.kernel.CloseHandle.argtypes = [ctypes.c_void_p]
        cls.kernel.CloseHandle.restype = ctypes.c_bool
        cls.erlang_build = tempfile.TemporaryDirectory(prefix="vp-erlang-process-test-")
        erlc = shutil.which("erlc")
        cls.erl = shutil.which("erl")
        if not erlc or not cls.erl:
            raise RuntimeError("Windows process integration tests require Erlang/OTP in PATH")
        subprocess.run(
            [erlc, "-o", cls.erlang_build.name, str(REPOSITORY / "src/engine/shell_ffi.erl")],
            check=True, capture_output=True, text=True, timeout=60,
        )

    @classmethod
    def tearDownClass(cls):
        cls.erlang_build.cleanup()

    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix="vp process ü ")
        self.directory = Path(self.temporary.name)
        self.state = self.directory / "state"
        self.processes = []
        self.handles = []
        self.environment = dict(os.environ, PYTHONUTF8="1", PYTHONIOENCODING="utf-8",
                                DATA_DIR=str(self.directory / "data"))

    def tearDown(self):
        # Every fixture is local to this test's private state directory.
        for invalid in self.state.glob("invalid.winjob") if self.state.exists() else []:
            invalid.unlink()
        self.control("stop-all", check=False)
        for process in self.processes:
            if process.poll() is None:
                process.kill()
            process.wait(timeout=15)
            for stream in (process.stdin, process.stdout, process.stderr):
                if stream is not None:
                    stream.close()
        for handle in self.handles:
            self.kernel.CloseHandle(handle)
        self.temporary.cleanup()

    def control(self, command, *arguments, check=True):
        result = subprocess.run(
            [self.helper, command, "--state", str(self.state), *arguments],
            capture_output=True, text=True, encoding="utf-8", timeout=35,
        )
        if check:
            self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def spawn(self, *arguments):
        process = subprocess.Popen(
            [self.helper, "run", "--owner", str(os.getpid()), "--state", str(self.state),
             "--", sys.executable, str(FIXTURE), *arguments],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, encoding="utf-8", env=self.environment,
        )
        self.processes.append(process)
        receipt = self.line(process)
        self.assertRegex(receipt, r"^VP_PROCESS_V1 [0-9a-f]{32}$")
        return process, receipt.split(" ")[1]

    def line(self, process):
        result = queue.Queue()
        thread = threading.Thread(target=lambda: result.put(process.stdout.readline()), daemon=True)
        thread.start()
        try:
            line = result.get(timeout=20)
        except queue.Empty:
            self.fail("process host did not produce a line before deadline")
        if not line:
            self.fail("process host closed output: " + process.stderr.read())
        return line.rstrip("\r\n")

    def tree(self):
        process, identity = self.spawn("tree", str(self.directory))
        self.assertEqual(self.line(process), "ready")
        handles = self.capture_tree()
        return process, identity, handles

    def capture_tree(self):
        handles = []
        deadline = time.monotonic() + 20
        for name in ("tree", "middle", "leaf"):
            path = self.directory / (name + ".pid")
            while not path.exists() or not path.read_text(encoding="ascii"):
                if time.monotonic() >= deadline:
                    self.fail("fixture tree did not become ready")
                time.sleep(0.02)
            handle = self.kernel.OpenProcess(0x100000, False, int(path.read_text(encoding="ascii")))
            self.assertTrue(handle, "fixture process must be live before cancellation")
            self.handles.append(handle)
            handles.append(handle)
        return handles

    def assert_stopped(self, handles):
        for handle in handles:
            self.assertEqual(self.kernel.WaitForSingleObject(handle, 15000), 0,
                             "contained descendant survived process-host cleanup")

    def test_argument_boundaries_unicode_quotes_and_shell_metacharacters(self):
        arguments = ["", "two words", 'embedded"quote', "trailing\\\\", 'slash\\"quote',
                     "& echo unintended > file", "$() ; %PATH%", "snowman ☃ 漢字"]
        process, _ = self.spawn("echo", *arguments)
        self.assertEqual(process.wait(timeout=15), 0, process.stderr.read())
        self.assertEqual(json.loads(process.stdout.read()), arguments)
        self.assertEqual(list(self.state.glob("*.winjob")), [])

    def test_exit_status_survives_child_output_closure(self):
        process, _ = self.spawn("exit-after-close")
        self.assertEqual(process.wait(timeout=15), 7, process.stderr.read())

    def test_control_pipe_eof_terminates_all_generations(self):
        process, _, handles = self.tree()
        process.stdin.close()
        process.stdin = None
        self.assertEqual(process.wait(timeout=20), 130, process.stderr.read())
        self.assert_stopped(handles)

    def test_verified_stop_waits_for_all_descendants(self):
        process, identity, handles = self.tree()
        self.control("stop", "--id", identity)
        process.wait(timeout=15)
        self.assert_stopped(handles)
        self.assertFalse((self.state / (identity + ".winjob")).exists())

    def test_killing_host_closes_job_and_reaps_stale_record(self):
        process, _, handles = self.tree()
        process.kill()
        process.wait(timeout=15)
        self.assert_stopped(handles)
        self.assertEqual(self.control("reap").stdout.strip(), "1")
        self.assertEqual(list(self.state.glob("*.winjob")), [])

    def test_reaper_preserves_live_owner_then_reaps_reused_owner_identity(self):
        process, identity, handles = self.tree()
        self.assertEqual(self.control("reap").stdout.strip(), "0")
        self.assertIsNone(process.poll())
        journal = self.state / (identity + ".winjob")
        lines = journal.read_text(encoding="utf-8").splitlines()
        lines[3] = str(int(lines[3]) + 1)
        journal.write_text("\n".join(lines) + "\n", encoding="utf-8")
        self.assertEqual(self.control("reap").stdout.strip(), "1")
        self.assert_stopped(handles)

    def test_stale_host_fingerprint_cannot_kill_an_unrelated_process(self):
        process, identity, handles = self.tree()
        unrelated = subprocess.Popen([sys.executable, str(FIXTURE), "sleep"])
        self.processes.append(unrelated)
        journal = self.state / (identity + ".winjob")
        lines = journal.read_text(encoding="utf-8").splitlines()
        lines[4] = str(unrelated.pid)
        lines[5] = "1"
        journal.write_text("\n".join(lines) + "\n", encoding="utf-8")
        self.assertEqual(self.control("reap").stdout.strip(), "1")
        self.assertIsNone(unrelated.poll(), "PID reuse must never terminate the replacement process")
        self.assert_stopped(handles)
        process.wait(timeout=15)

    def test_owner_death_terminates_host_and_tree(self):
        owner = subprocess.Popen(
            [sys.executable, str(FIXTURE), "owner", self.helper, str(self.state), str(self.directory)],
            env=self.environment,
        )
        self.processes.append(owner)
        handles = self.capture_tree()
        host_pid = int((self.directory / "host.pid").read_text(encoding="ascii"))
        host_handle = self.kernel.OpenProcess(0x100000, False, host_pid)
        self.assertTrue(host_handle)
        self.handles.append(host_handle)
        owner.kill()
        owner.wait(timeout=15)
        self.assert_stopped(handles + [host_handle])

    def test_invalid_journal_fails_closed_without_stopping_live_work(self):
        process, _, _ = self.tree()
        (self.state / "invalid.winjob").write_text("invalid\n", encoding="utf-8")
        result = self.control("reap", check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertIsNone(process.poll())
        self.assertTrue((self.state / "invalid.winjob").exists())

    def test_console_mode_accepts_closed_input(self):
        result = subprocess.run(
            [self.helper, "run", "--owner", str(os.getpid()), "--state", str(self.state),
             "--no-stdin-monitor", "--quiet-ready", "--", sys.executable, str(FIXTURE), "echo", "console"],
            stdin=subprocess.DEVNULL, capture_output=True, text=True, encoding="utf-8",
            env=self.environment, timeout=15,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(result.stdout), ["console"])

    def test_argument_frame_rejects_truncation_bad_utf8_and_extra_data(self):
        def frame(payload):
            return b"VPA1" + struct.pack("<I", len(payload)) + payload

        invalid = [
            b"bad frame",
            b"VPA1" + struct.pack("<I", 1048577),
            b"VPA1" + struct.pack("<I", 12) + b"short",
            frame(struct.pack("<II", 1, 1) + b"\xff"),
            frame(struct.pack("<II", 1, 1) + b"\0"),
            frame(struct.pack("<II", 1, 3) + b"run" + b"extra"),
        ]
        for payload in invalid:
            with self.subTest(payload=payload):
                result = subprocess.run(
                    [self.helper, "--stdin-argv"], input=payload,
                    capture_output=True, timeout=15,
                )
                self.assertEqual(result.returncode, 125)
                self.assertNotIn(b"VP_PROCESS_V1", result.stdout)

    @staticmethod
    def erlang_binary(value):
        return "<<" + ",".join(str(byte) for byte in str(value).encode("utf-8")) + ">>"

    def erlang(self, expression):
        return subprocess.run(
            [self.erl, "-noshell", "-pa", self.erlang_build.name, "-eval",
             "io:setopts(standard_io,[{encoding,unicode}])," + expression],
            capture_output=True, text=True, encoding="utf-8", env=self.environment, timeout=45,
        )

    def test_erlang_adapter_consumes_receipt_and_preserves_output(self):
        arguments = [str(FIXTURE), "echo", "", 'a\\"b', "ü nicode", "漢字 ☃", "& no-shell",
                     'two "quoted words"', "trailing\\\\", "line\nbreak", "tab\tvalue", ""]
        expression = (
            "{ok,P}=shell_ffi:open_streaming_port(" + self.erlang_binary(sys.executable) + ",[" +
            ",".join(self.erlang_binary(argument) for argument in arguments) + "]),"
            "F=fun Loop()->case shell_ffi:read_line(P) of "
            "{output_line,B}->io:put_chars([B,<<10>>]),Loop();"
            "end_of_stream->Loop();{process_exit,C}->shell_ffi:close_port(P),halt(C);"
            "{stream_error,E}->io:format(\"~p\",[E]),halt(99) end end,F()."
        )
        result = self.erlang(expression)
        self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
        self.assertEqual(json.loads(result.stdout), arguments[2:])

    def test_erlang_worker_death_cannot_orphan_its_tree(self):
        arguments = [str(FIXTURE), "tree", str(self.directory)]
        expression = (
            "Parent=self(),Owner=spawn(fun()->{ok,P}=shell_ffi:open_streaming_port(" +
            self.erlang_binary(sys.executable) + ",[" +
            ",".join(self.erlang_binary(argument) for argument in arguments) + "]),"
            "{output_line,<<\"ready\">>}=shell_ffi:read_line(P),Parent!ready,"
            "receive finish->ok end end),receive ready->ok after 20000->halt(98) end,"
            "exit(Owner,kill),timer:sleep(2000),halt(0)."
        )
        result = self.erlang(expression)
        self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
        for name in ("tree", "middle", "leaf"):
            pid = int((self.directory / (name + ".pid")).read_text(encoding="ascii"))
            handle = self.kernel.OpenProcess(0x100000, False, pid)
            if handle:
                self.handles.append(handle)
                self.assert_stopped([handle])


if __name__ == "__main__":
    unittest.main()
