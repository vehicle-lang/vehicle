"""Processes that can be killed along with every process that they start."""

import os
import signal
import subprocess
import sys
from typing import Any, Dict, Sequence


def start_process(command: Sequence[str], **options: Any) -> "subprocess.Popen[Any]":
    """
    Starts a process in a new process group, so that it does not receive
    Ctrl+C, and can be killed with `kill_process_group`. The options are those
    of `subprocess.Popen`.
    """
    group: Dict[str, Any] = {}
    if sys.platform == "win32":
        group["creationflags"] = subprocess.CREATE_NEW_PROCESS_GROUP
    else:
        group["start_new_session"] = True
    return subprocess.Popen(command, **group, **options)


def kill_process_group(process: "subprocess.Popen[Any]") -> None:
    """
    Kills a process started by `start_process` and every process it started.
    The process must not have been waited for, as its ID may then be reused.
    """
    if sys.platform == "win32":
        subprocess.run(
            ["taskkill", "/F", "/T", "/PID", str(process.pid)],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        process.kill()
    else:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
