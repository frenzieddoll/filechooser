#!/usr/bin/env python3
"""D-Bus integration test of the filechooser backend.

Run by tests/dbus-integration.sh inside a private session bus with
tests/dbus-backend.el serving org.gnu.Emacs.FileChooser.
"""
import sys
import time

import gi

gi.require_version("Gio", "2.0")
from gi.repository import Gio, GLib  # noqa: E402

NAME = "org.gnu.Emacs.FileChooser"
PATH = "/org/freedesktop/portal/desktop"
IFACE = "org.freedesktop.impl.portal.FileChooser"

bus = Gio.bus_get_sync(Gio.BusType.SESSION, None)
loop = GLib.MainContext.default()
failures = 0
counter = 0


def check(name, cond, detail=""):
    global failures
    print(("ok   " if cond else "FAIL ") + name + (f"  {detail}" if detail else ""))
    if not cond:
        failures += 1


def handle():
    global counter
    counter += 1
    return f"{PATH}/request/1_1/t{counter}"


def args(method, title, options, h=None):
    h = h or handle()
    if method == "SaveFiles":
        sig = "(osssa{sv})"
    else:
        sig = "(osssa{sv})"
    return h, GLib.Variant(sig, (h, "test.app", "", title, options))


def call(method, title, options=None, timeout=10000):
    h, params = args(method, title, options or {})
    reply = bus.call_sync(NAME, PATH, IFACE, method, params, None,
                          Gio.DBusCallFlags.NONE, timeout, None)
    return reply


def call_async(method, title, options=None):
    h, params = args(method, title, options or {})
    result = {}

    def done(source, res):
        try:
            result["reply"] = source.call_finish(res)
        except GLib.Error as e:
            result["error"] = e

    bus.call(NAME, PATH, IFACE, method, params, None,
             Gio.DBusCallFlags.NONE, 20000, None, done)
    return h, result


def wait(pred, seconds=10):
    end = time.time() + seconds
    while not pred() and time.time() < end:
        loop.iteration(False)
        time.sleep(0.01)
    return pred()


# Wait for the backend to own its name.
check("backend started", wait(lambda: bus.call_sync(
    "org.freedesktop.DBus", "/org/freedesktop/DBus", "org.freedesktop.DBus",
    "NameHasOwner", GLib.Variant("(s)", (NAME,)), None,
    Gio.DBusCallFlags.NONE, 1000, None).unpack()[0], 30))

r = call("OpenFile", "ok")
check("OpenFile success signature", r.get_type_string() == "(ua{sv})",
      r.get_type_string())
code, results = r.unpack()
check("OpenFile success code", code == 0, str(code))
check("OpenFile URI escaped",
      results.get("uris") == ["file:///tmp/%E6%97%A5%E6%9C%AC%20a.txt"],
      str(results))

code, results = call("OpenFile", "ok",
                     {"multiple": GLib.Variant("b", True)}).unpack()
check("OpenFile multiple", code == 0 and results.get("uris") ==
      ["file:///tmp/a", "file:///tmp/b%20c"], str(results))

code, results = call("OpenFile", "ok",
                     {"directory": GLib.Variant("b", True)}).unpack()
check("OpenFile directory", code == 0 and results.get("uris") ==
      ["file:///tmp/dir"], str(results))

r = call("OpenFile", "cancel")
check("OpenFile cancel", r.unpack() == (1, {}), str(r.unpack()))

r = call("OpenFile", "error")
check("OpenFile error", r.unpack()[0] == 2, str(r.unpack()))

r = call("SaveFile", "ok", {"current_name": GLib.Variant("s", "new.txt")})
check("SaveFile success", r.unpack()[0] == 0, str(r.unpack()))

r = call("SaveFiles", "ok", {
    "current_folder": GLib.Variant("ay", b"/tmp\0"),
    "files": GLib.Variant("aay", [b"x.txt\0"])})
check("SaveFiles success", r.unpack()[0] == 0, str(r.unpack()))

# Request.Close stops a selection in progress.
h, res = call_async("OpenFile", "wait")
time.sleep(0.5)
loop.iteration(False)
bus.call_sync(NAME, h, "org.freedesktop.impl.portal.Request", "Close", None,
              None, Gio.DBusCallFlags.NONE, 5000, None)
check("Close answers the request", wait(lambda: res), str(res))
check("Closed request is cancelled",
      "reply" in res and res["reply"].unpack()[0] == 1, str(res))

# A newer request supersedes the active one.
h1, res1 = call_async("OpenFile", "wait")
time.sleep(0.5)
loop.iteration(False)
h2, res2 = call_async("OpenFile", "ok")
check("Superseded request answered", wait(lambda: res1), str(res1))
check("Superseded request cancelled",
      "reply" in res1 and res1["reply"].unpack()[0] == 1, str(res1))
check("New request answered", wait(lambda: res2), str(res2))
check("New request succeeded",
      "reply" in res2 and res2["reply"].unpack()[0] == 0, str(res2))

# Twenty requests in a row, alternating success and cancellation.
codes = [call("OpenFile", "ok" if i % 2 else "cancel").unpack()[0]
         for i in range(20)]
check("20 sequential requests", codes == [1, 0] * 10, str(codes))

# The Request objects are gone.
try:
    bus.call_sync(NAME, h, "org.freedesktop.impl.portal.Request", "Close",
                  None, None, Gio.DBusCallFlags.NONE, 2000, None)
    check("Request object removed", False)
except GLib.Error as e:
    check("Request object removed (no handler answers)", True,
          e.message.split(":")[0])

print(f"{failures} failure(s)")
sys.exit(1 if failures else 0)
