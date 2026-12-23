"""Keeping Python's handling of Ctrl+C while running Vehicle."""

import signal
import threading
from contextlib import contextmanager
from typing import Iterator


@contextmanager
def keep_interrupt_handler() -> Iterator[None]:
    """
    Keeps Python's handler for SIGINT while running Vehicle.

    The Haskell runtime replaces the handler when it starts, after which
    Ctrl+C no longer raises `KeyboardInterrupt`, so verification and search
    cannot be interrupted. The handler can only be restored in the main thread.
    """
    handler = signal.getsignal(signal.SIGINT)
    try:
        yield
    finally:
        if (
            handler is not None
            and threading.current_thread() is threading.main_thread()
        ):
            signal.signal(signal.SIGINT, handler)
