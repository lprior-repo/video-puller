"""Small Win32 test helpers scoped to windows owned by known test processes.

No global keystrokes, screenshots of unrelated windows, or third-party UI packages.
PrintWindow renders the actual HWND into a PNG even on an unattended CI desktop.
"""

import ctypes
from ctypes import wintypes
from dataclasses import dataclass
import os
from pathlib import Path
import struct
import time
import zlib


if os.name == "nt":
    kernel = ctypes.WinDLL("kernel32", use_last_error=True)
    user = ctypes.WinDLL("user32", use_last_error=True)
    gdi = ctypes.WinDLL("gdi32", use_last_error=True)
    CALLBACK = ctypes.WINFUNCTYPE(wintypes.BOOL, wintypes.HWND, wintypes.LPARAM)
    kernel.CreateToolhelp32Snapshot.argtypes = [wintypes.DWORD, wintypes.DWORD]
    kernel.CreateToolhelp32Snapshot.restype = wintypes.HANDLE
    kernel.Process32FirstW.argtypes = [wintypes.HANDLE, ctypes.c_void_p]
    kernel.Process32NextW.argtypes = [wintypes.HANDLE, ctypes.c_void_p]
    kernel.CloseHandle.argtypes = [wintypes.HANDLE]
    user.EnumWindows.argtypes = [CALLBACK, wintypes.LPARAM]
    user.EnumChildWindows.argtypes = [wintypes.HWND, CALLBACK, wintypes.LPARAM]
    user.GetWindowThreadProcessId.argtypes = [wintypes.HWND, ctypes.POINTER(wintypes.DWORD)]
    user.GetWindowTextLengthW.argtypes = [wintypes.HWND]
    user.GetWindowTextW.argtypes = [wintypes.HWND, wintypes.LPWSTR, ctypes.c_int]
    user.GetClassNameW.argtypes = [wintypes.HWND, wintypes.LPWSTR, ctypes.c_int]
    user.IsWindowVisible.argtypes = [wintypes.HWND]
    user.IsWindowEnabled.argtypes = [wintypes.HWND]
    user.PostMessageW.argtypes = [wintypes.HWND, wintypes.UINT, wintypes.WPARAM, wintypes.LPARAM]
    user.GetWindowRect.argtypes = [wintypes.HWND, ctypes.POINTER(wintypes.RECT)]
    user.PrintWindow.argtypes = [wintypes.HWND, wintypes.HDC, wintypes.UINT]
    user.GetDC.argtypes = [wintypes.HWND]
    user.GetDC.restype = wintypes.HDC
    user.ReleaseDC.argtypes = [wintypes.HWND, wintypes.HDC]
    gdi.CreateCompatibleDC.argtypes = [wintypes.HDC]
    gdi.CreateCompatibleDC.restype = wintypes.HDC
    gdi.CreateDIBSection.argtypes = [wintypes.HDC, ctypes.c_void_p, wintypes.UINT,
                                   ctypes.POINTER(ctypes.c_void_p), wintypes.HANDLE, wintypes.DWORD]
    gdi.CreateDIBSection.restype = wintypes.HBITMAP
    gdi.SelectObject.argtypes = [wintypes.HDC, wintypes.HGDIOBJ]
    gdi.SelectObject.restype = wintypes.HGDIOBJ
    gdi.DeleteObject.argtypes = [wintypes.HGDIOBJ]
    gdi.DeleteDC.argtypes = [wintypes.HDC]
    user.SetProcessDPIAware()


@dataclass(frozen=True)
class Window:
    handle: int
    pid: int
    title: str
    class_name: str
    visible: bool
    enabled: bool


class ProcessEntry(ctypes.Structure):
    _fields_ = [("size", wintypes.DWORD), ("usage", wintypes.DWORD),
                ("pid", wintypes.DWORD), ("heap", ctypes.c_size_t),
                ("module", wintypes.DWORD), ("threads", wintypes.DWORD),
                ("parent", wintypes.DWORD), ("priority", wintypes.LONG),
                ("flags", wintypes.DWORD), ("image", wintypes.WCHAR * 260)]


class BitmapHeader(ctypes.Structure):
    _fields_ = [("size", wintypes.DWORD), ("width", wintypes.LONG),
                ("height", wintypes.LONG), ("planes", wintypes.WORD),
                ("bits", wintypes.WORD), ("compression", wintypes.DWORD),
                ("image_size", wintypes.DWORD), ("xppm", wintypes.LONG),
                ("yppm", wintypes.LONG), ("used", wintypes.DWORD),
                ("important", wintypes.DWORD)]


def descendants(process_ids):
    """Return live IDs related to the supplied test roots, including the roots."""
    result = set(process_ids)
    snapshot = kernel.CreateToolhelp32Snapshot(2, 0)
    if snapshot == ctypes.c_void_p(-1).value:
        raise ctypes.WinError(ctypes.get_last_error())
    try:
        entry = ProcessEntry()
        entry.size = ctypes.sizeof(entry)
        more = kernel.Process32FirstW(snapshot, ctypes.byref(entry))
        parents = {}
        while more:
            parents[entry.pid] = entry.parent
            more = kernel.Process32NextW(snapshot, ctypes.byref(entry))
        while True:
            children = {pid for pid, parent in parents.items() if parent in result}
            if children <= result:
                return result
            result.update(children)
    finally:
        kernel.CloseHandle(snapshot)


def _describe(handle):
    pid = wintypes.DWORD()
    user.GetWindowThreadProcessId(handle, ctypes.byref(pid))
    title = ctypes.create_unicode_buffer(min(user.GetWindowTextLengthW(handle) + 1, 65536))
    user.GetWindowTextW(handle, title, len(title))
    kind = ctypes.create_unicode_buffer(256)
    user.GetClassNameW(handle, kind, len(kind))
    return Window(handle, pid.value, title.value, kind.value,
                  bool(user.IsWindowVisible(handle)), bool(user.IsWindowEnabled(handle)))


def windows(process_ids, visible_only=True):
    result = []
    allowed = set(process_ids)

    @CALLBACK
    def collect(handle, _):
        item = _describe(handle)
        if item.pid in allowed and (item.visible or not visible_only):
            result.append(item)
        return True

    user.EnumWindows(collect, 0)
    return result


def children(window):
    result = []

    @CALLBACK
    def collect(handle, _):
        item = _describe(handle)
        if item.pid == window.pid:
            result.append(item)
        return True

    user.EnumChildWindows(window.handle, collect, 0)
    return result


def wait_window(process_ids, predicate=lambda item: True, timeout=30):
    deadline = time.monotonic() + timeout
    latest = []
    while time.monotonic() < deadline:
        latest = windows(descendants(process_ids))
        for item in latest:
            if predicate(item):
                return item
        time.sleep(0.1)
    raise AssertionError("Expected test window did not appear: " + repr(latest))


def click_button(window, caption):
    normalized = lambda value: " ".join(value.replace("&", "").split())
    matches = [item for item in children(window)
               if item.visible and item.enabled and normalized(item.title) == normalized(caption)]
    if len(matches) != 1:
        raise AssertionError("Expected one enabled button %r: %r" % (caption, children(window)))
    button = matches[0]
    if _describe(window.handle).pid != window.pid or _describe(button.handle).pid != window.pid:
        raise AssertionError("The test window changed ownership")
    if not user.PostMessageW(button.handle, 0x00F5, 0, 0):  # BM_CLICK, no global input
        raise ctypes.WinError(ctypes.get_last_error())


def close_window(window):
    if _describe(window.handle).pid != window.pid:
        raise AssertionError("The test window changed ownership")
    if not user.PostMessageW(window.handle, 0x0010, 0, 0):
        raise ctypes.WinError(ctypes.get_last_error())


def capture_window(window, destination):
    if _describe(window.handle).pid != window.pid:
        raise AssertionError("The test window changed ownership")
    rectangle = wintypes.RECT()
    if not user.GetWindowRect(window.handle, ctypes.byref(rectangle)):
        raise ctypes.WinError(ctypes.get_last_error())
    width, height = rectangle.right - rectangle.left, rectangle.bottom - rectangle.top
    if not 0 < width <= 8192 or not 0 < height <= 8192:
        raise ValueError("Unexpected window dimensions")
    header = BitmapHeader(ctypes.sizeof(BitmapHeader), width, -height, 1, 32, 0, 0, 0, 0, 0, 0)
    screen = user.GetDC(None)
    memory = gdi.CreateCompatibleDC(screen)
    bits = ctypes.c_void_p()
    bitmap = gdi.CreateDIBSection(screen, ctypes.byref(header), 0, ctypes.byref(bits), None, 0)
    previous = None
    try:
        if not screen or not memory or not bitmap:
            raise ctypes.WinError(ctypes.get_last_error())
        previous = gdi.SelectObject(memory, bitmap)
        if not user.PrintWindow(window.handle, memory, 2):
            raise ctypes.WinError(ctypes.get_last_error())
        bgra = ctypes.string_at(bits, width * height * 4)
        scanlines = bytearray()
        for y in range(height):
            scanlines.append(0)
            row = bgra[y * width * 4:(y + 1) * width * 4]
            for x in range(0, len(row), 4):
                scanlines.extend((row[x + 2], row[x + 1], row[x]))

        def chunk(kind, data):
            return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data) & 0xffffffff)

        path = Path(destination)
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
                         + chunk(b"IDAT", zlib.compress(scanlines)) + chunk(b"IEND", b""))
        return path
    finally:
        if previous:
            gdi.SelectObject(memory, previous)
        if bitmap:
            gdi.DeleteObject(bitmap)
        if memory:
            gdi.DeleteDC(memory)
        if screen:
            user.ReleaseDC(None, screen)
