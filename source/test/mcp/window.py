"""Answers the window of the approval. It belongs to the same user, so this is
possible, see the limits in doc/mcp-server.md."""
import ctypes, time
from ctypes import wintypes as w

u = ctypes.windll.user32
u.SendMessageW.argtypes = [w.HWND, w.UINT, w.WPARAM, w.LPARAM]
u.SendMessageW.restype = ctypes.c_ssize_t
CALLBACK = ctypes.WINFUNCTYPE(w.BOOL, w.HWND, w.LPARAM)


def name(h, f):
    b = ctypes.create_unicode_buffer(256)
    f(h, b, 256)
    return b.value


def text(h):
    n = u.SendMessageW(h, 14, 0, 0)
    b = ctypes.create_unicode_buffer(n + 1)
    u.SendMessageW(h, 13, n + 1, ctypes.addressof(b))
    return b.value


def children(h):
    r = []
    u.EnumChildWindows(h, CALLBACK(lambda c, _: r.append(c) or True), 0)
    return r


class Window:
    """Waits for the window of a script below the folder"""

    def __init__(self, folder, timeout=20, server=None):
        """server: do not wait any longer if it has answered"""
        end = time.time() + timeout
        self.h = None
        while not self.h and time.time() < end and not (server and server.q.qsize()):
            found = []
            u.EnumWindows(CALLBACK(lambda h, _: found.append(h) or True), 0)
            for h in found:
                if name(h, u.GetClassNameW) == "TFormApproveRun" and u.IsWindowVisible(h) \
                        and any(folder.lower() in text(c).lower() for c in children(h)):
                    self.h = h
            time.sleep(0.05)
        self.texts = [text(c) for c in children(self.h)] if self.h else []
        self.all = "\n".join(self.texts)
        self.files = self.items() if self.h else []

    def enabled(self, caption):
        return bool(u.IsWindowEnabled(self.button(caption)))

    def button(self, caption):
        return next(c for c in children(self.h) if text(c).replace("&", "") == caption)

    def click(self, caption):
        b = self.button(caption)
        u.PostMessageW(self.h, 0x111, 0, w.LPARAM(b))

    def wait_enabled(self, caption, timeout=5):
        end = time.time() + timeout
        while not self.enabled(caption) and time.time() < end:
            time.sleep(0.05)

    def items(self):
        """Entries of the list of files"""
        c = next(c for c in children(self.h) if name(c, u.GetClassNameW) == "TComboBox") \
            if u.IsWindow(self.h) else None
        return self.files if c is None else read_items(c)


def read_items(c):
    r = []
    for i in range(u.SendMessageW(c, 0x146, 0, 0)):
        b = ctypes.create_unicode_buffer(u.SendMessageW(c, 0x149, i, 0) + 1)
        u.SendMessageW(c, 0x148, i, ctypes.addressof(b))
        r.append(b.value)
    return r
