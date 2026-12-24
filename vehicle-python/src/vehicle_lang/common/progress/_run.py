"""
A run of `verify` or `search`, which produces progress events as it proceeds,
and can be iterated either synchronously or asynchronously, and cancelled.
"""

import asyncio
import threading
from abc import ABC, abstractmethod
from types import TracebackType
from typing import AsyncIterator, Callable, Generator, Iterator, Optional, Type

from .._cancellation import Cancellation, Cancelled
from ._events import ProgressEvent


class Execution(ABC):
    """
    The work done by a run once it has started, e.g. a solver that is
    deciding the queries in a verification cache.

    Its events are only ever requested by one thread at a time. If the
    `Cancellation` that it was started with is cancelled, which may be while
    an event is being produced, then the event should be produced or fail soon,
    after which any events or exceptions are ignored.
    """

    @abstractmethod
    def events(self) -> Iterator[ProgressEvent]:
        """The progress events of the run, which is called once."""

    @abstractmethod
    def close(self) -> None:
        """
        Releases the resources of the execution, once its events are no longer
        being produced, either because all of them have been or because it was
        cancelled.
        """


class Run:
    """
    A run of `vehicle_lang.verification.verify` or
    `vehicle_lang.searching.search`, which produces progress events, described
    in `vehicle_lang.common.progress`, as it proceeds.

    Nothing is done until the run is iterated over, either synchronously, with
    `for event in run`, or asynchronously, without blocking the event loop,
    with `async for event in run`. The problems that prevent the run from
    starting, e.g. a solver that cannot be found, are raised when iteration
    starts, before any event is produced. A run can only be iterated over once.
    The work done before the first event, e.g. compiling a specification, can
    also be cancelled.

    A run can be cancelled by calling `cancel`, from any thread, after which
    iteration ends without producing any more events, and so without a
    `RunFinish` event. A run is also cancelled if iteration ends early, i.e.
    by closing the iterator, by breaking out of a `for` loop over it in a
    `with` block, or by cancelling the task that is iterating over it
    asynchronously, or if an exception is raised while it is being iterated
    over, e.g. `KeyboardInterrupt`.

    Use it as a context manager to ensure that it is cancelled if it is not
    iterated over to the end:

        with verify(cache, solver="my-solver") as run:
            for event in run:
                ...
    """

    def __init__(self, start: Callable[[Cancellation], Execution]) -> None:
        """
        :param start: starts the run, raising the problems that prevent it from
            starting. It is called once, when iteration starts, and may be
            called in a thread other than the one that created the run. It is
            given the cancellation of the run.
        """
        self._start: Optional[Callable[[Cancellation], Execution]] = start
        self._cancellation = Cancellation()
        self._finished = False
        self._lock = threading.Lock()

    @property
    def cancelled(self) -> bool:
        """Whether the run has been cancelled."""
        return self._cancellation.cancelled

    def cancel(self) -> None:
        """
        Cancels the run, killing the solver if it is running. It may be called
        from any thread, and does nothing if the run has already finished or
        been cancelled. If the run is producing an event, e.g. a search that
        is optimising a candidate witness, then it may only stop once the work
        for that event is done.
        """
        with self._lock:
            if not self._finished:
                self._cancellation.cancel()

    def __enter__(self) -> "Run":
        return self

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc: Optional[BaseException],
        traceback: Optional[TracebackType],
    ) -> None:
        self.cancel()

    def __iter__(self) -> Generator[ProgressEvent, None, None]:
        execution = self._begin()
        if execution is None:
            return
        events = execution.events()
        try:
            while (event := self._next(events)) is not None:
                yield event
        except BaseException:
            self.cancel()
            raise
        self._end(execution)

    async def __aiter__(self) -> AsyncIterator[ProgressEvent]:
        try:
            execution = await asyncio.to_thread(self._begin)
        except asyncio.CancelledError:
            # The thread that is starting the run closes its execution.
            self.cancel()
            raise
        if execution is None:
            return
        events = execution.events()
        try:
            # The events are produced in another thread, as producing one may
            # take a long time, e.g. waiting for the solver.
            while (event := await asyncio.to_thread(self._next, events)) is not None:
                yield event
        except BaseException:
            # If the task was cancelled while an event was being produced,
            # the thread producing it is still running, so the execution is
            # only interrupted, and is not closed.
            self.cancel()
            raise
        self._end(execution)

    def _begin(self) -> Optional[Execution]:
        """
        Starts the run, returning its execution, or `None` if the run was
        cancelled before it started.
        """
        with self._lock:
            start, self._start = self._start, None
            if start is None:
                raise RuntimeError("A run can only be iterated over once.")
        if self.cancelled:
            return None
        try:
            execution = start(self._cancellation)
        except Cancelled:
            return None
        if self.cancelled:
            # Cancelled while starting.
            execution.close()
            return None
        return execution

    def _next(self, events: Iterator[ProgressEvent]) -> Optional[ProgressEvent]:
        """
        The next event, or `None` if there are no more or the run has been
        cancelled, in which case any exception raised by the cancelled
        execution is ignored.
        """
        if self.cancelled:
            return None
        try:
            event = next(events, None)
        except Exception:
            if self.cancelled:
                return None
            raise
        return None if self.cancelled else event

    def _end(self, execution: Execution) -> None:
        """Closes the execution, once its events are no longer being produced."""
        with self._lock:
            self._finished = not self.cancelled
        execution.close()
