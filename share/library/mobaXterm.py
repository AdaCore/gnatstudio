"""mobaXterm support

This plugin fixes an issue where GNAT Studio stays stuck
always on top of other windows when running over a remote
connection via MobaXterm's X server on Windows.

Enable this plugin if you use this setup and experience window
focus issues.
"""

import os
import shutil
import subprocess
import threading
import time
import GPS
from gi.repository import GLib

_lock = threading.Lock()
_logger = GPS.Logger("MOBAXTERM")


def _log(msg):
    """Safely write to the GNAT Studio Messages console from any thread."""
    _logger.log(msg + "\n")
    GLib.idle_add(lambda: GPS.Console().write(msg + "\n") and False)


def _strip_above():
    # Prevent multiple overlapping checks if hooks fire rapidly
    if not _lock.acquire(blocking=False):
        return

    try:
        time.sleep(0.25)  # give the WM a moment to actually apply the state
        pid = os.getpid()

        try:
            win_ids = (
                subprocess.check_output(
                    ["xdotool", "search", "--pid", str(pid), "--name", "GNAT Studio"],
                    stderr=subprocess.DEVNULL,
                    timeout=2,
                )
                .decode()
                .strip()
                .splitlines()
            )
        except Exception:
            return

        for wid in win_ids:
            try:
                raw = subprocess.check_output(
                    ["xprop", "-id", wid, "_NET_WM_STATE"],
                    stderr=subprocess.DEVNULL,
                    timeout=2,
                ).decode()
            except Exception:
                continue

            if "_NET_WM_STATE_ABOVE" not in raw:
                continue

            try:
                states = raw.split("=", 1)[1].strip()
                parts = [s.strip() for s in states.split(",") if s.strip()]
                parts = [p for p in parts if p != "_NET_WM_STATE_ABOVE"]

                if parts:
                    subprocess.call(
                        [
                            "xprop",
                            "-id",
                            wid,
                            "-f",
                            "_NET_WM_STATE",
                            "32a",
                            "-set",
                            "_NET_WM_STATE",
                            ",".join(parts),
                        ],
                        stderr=subprocess.DEVNULL,
                        timeout=2,
                    )
                else:
                    subprocess.call(
                        ["xprop", "-id", wid, "-remove", "_NET_WM_STATE"],
                        stderr=subprocess.DEVNULL,
                        timeout=2,
                    )

                _log(f"Removed _NET_WM_STATE_ABOVE from window {wid}")

            except Exception:
                continue

    finally:
        _lock.release()


def _on_hook(hook_name):
    if not os.environ.get("DISPLAY"):
        return

    #  verify both xdotool and xprop exist
    missing = [cmd for cmd in ("xdotool", "xprop") if not shutil.which(cmd)]
    if missing:
        _logger.log(f"Can't fix focus: missing {', '.join(missing)}")
        return

    # Run off the main thread so we don't block GNAT Studio's UI
    # and never prevents GNAT Studio from exiting cleanly
    threading.Thread(target=_strip_above, daemon=True).start()


GPS.Hook("gps_started").add(_on_hook)
GPS.Hook("project_view_changed").add(_on_hook)
