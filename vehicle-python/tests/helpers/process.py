"""Running the `vehicle` executable, as a user does."""

import subprocess
import sys


def start_vehicle(*args: str) -> "subprocess.Popen[str]":
    """Starts `vehicle` with the arguments, capturing its output."""
    return subprocess.Popen(
        [sys.executable, "-m", "vehicle_lang", *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )


def run_vehicle(*args: str) -> "subprocess.CompletedProcess[str]":
    """Runs `vehicle` with the arguments to completion, capturing its output."""
    return subprocess.run(
        [sys.executable, "-m", "vehicle_lang", *args],
        capture_output=True,
        text=True,
        timeout=60,
    )
