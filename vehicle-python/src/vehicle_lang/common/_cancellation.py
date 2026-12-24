"""Cancelling operations that are running in another thread."""

import threading
from typing import Callable, List

from .compiler.error import VehicleError


class Cancelled(VehicleError):
    """Raised by an operation that was cancelled before it finished."""


class Cancellation:
    """
    Cancels the operations that it is given to, e.g. by a button in a user
    interface:

        cancellation = Cancellation()
        task = asyncio.to_thread(
            compile_search, "spec.vcl", "cache", cancellation=cancellation
        )
        ...
        cancellation.cancel()

    An operation that is cancelled raises `Cancelled`. Once cancelled, it
    remains so, and so each operation that is to be cancelled separately needs
    its own.
    """

    def __init__(self) -> None:
        self._cancelled = False
        self._callbacks: List[Callable[[], None]] = []
        # Held while the callbacks are called, so that none are being called
        # once they have been unregistered.
        self._lock = threading.RLock()

    @property
    def cancelled(self) -> bool:
        """Whether `cancel` has been called."""
        return self._cancelled

    def cancel(self) -> None:
        """
        Cancels the operations. It may be called from any thread, and does
        nothing if it has already been called.
        """
        with self._lock:
            if self._cancelled:
                return
            self._cancelled = True
            for callback in self._callbacks:
                callback()
            self._callbacks.clear()

    def raise_if_cancelled(self) -> None:
        """:raises Cancelled: if `cancel` has been called."""
        if self._cancelled:
            raise Cancelled()

    def register(self, callback: Callable[[], None]) -> None:
        """
        Registers a function that interrupts an operation, e.g. by killing a
        process, which is called in the thread that calls `cancel`.

        :raises Cancelled: if `cancel` has already been called.
        """
        with self._lock:
            self.raise_if_cancelled()
            self._callbacks.append(callback)

    def unregister(self, callback: Callable[[], None]) -> None:
        """
        Removes a function that was registered. It is not running when this
        returns, and will not be called again.
        """
        with self._lock:
            if callback in self._callbacks:
                self._callbacks.remove(callback)
