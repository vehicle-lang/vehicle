"""
The locations and reading of the files in the cache that `vehicle compile
queries` and `vehicle compile search` write, and the reading and
writing of the results of verifying and searching the properties in it. The
types of the contents of the files written by Vehicle are defined in
`vehicle_lang.common.compiler._haskell.verification`.

Each backend owns a fixed set of files in the cache, so that compiling for one
backend does not remove the output of the other. The file names, and which
backend owns each of them, must be kept in sync with `Vehicle.Verify.Cache` in
the Haskell implementation.
"""

import json
import threading
from abc import ABC, abstractmethod
from contextlib import contextmanager
from dataclasses import dataclass
from enum import Enum
from pathlib import Path
from typing import (
    Any,
    ClassVar,
    Dict,
    Generic,
    Iterator,
    Optional,
    Self,
    Type,
    TypeVar,
)
from weakref import WeakValueDictionary

from ._cancellation import Cancellation
from .compiler._haskell.decode import DecodeError, JsonValue, decode
from .compiler._haskell.program import BooleanTree, Main, Program
from .compiler._haskell.verification import (
    PropertyAddress,
    PropertyPlan,
    PropertyVerificationPlan,
    QueryAddress,
    SearchCacheIndex,
    SpecificationCacheIndex,
    multi_property_leaves,
)
from .compiler.error import VehicleError
from .progress import Falsified, Inconclusive, PropertyResult, Verified

_T = TypeVar("_T")

CACHE_MARKER_FILE_NAME = ".vcl-cache"
CACHE_INDEX_FILE_NAME = ".vcl-cache-index"
SEARCH_INDEX_FILE_NAME = ".vcl-search-index"
WITNESS_PREDICATES_FILE_NAME = ".vcl-witness-predicates"
SEARCH_PROGRAM_FILE_NAME = ".vcl-search-program"
NETWORKS_FOLDER_NAME = ".vcl-networks"
SPECIFICATION_FILE_EXTENSION = ".vcl"


class CacheBackend(Enum):
    """The backends whose output can be stored in a cache."""

    VERIFICATION = "verification"
    SEARCH = "search"

    def compile_command(self) -> str:
        """The command that compiles a specification for the backend."""
        if self is CacheBackend.VERIFICATION:
            return "vehicle compile queries"
        assert self is CacheBackend.SEARCH
        return "vehicle compile search"

    def compile_function(self) -> str:
        """The Python function that compiles a specification for the backend."""
        if self is CacheBackend.VERIFICATION:
            return "compile_queries"
        assert self is CacheBackend.SEARCH
        return "compile_search"

    def index_file_name(self) -> str:
        """The name of the file of the index of the backend's output."""
        if self is CacheBackend.VERIFICATION:
            return CACHE_INDEX_FILE_NAME
        assert self is CacheBackend.SEARCH
        return SEARCH_INDEX_FILE_NAME


################################################################################
# Errors


@dataclass(eq=False)
class VerificationCacheError(VehicleError):
    """
    Raised when a file in the verification cache cannot be read or decoded.
    """

    file: Path
    reason: str

    def __str__(self) -> str:
        return (
            f"Unable to read the verification cache file '{self.file}': {self.reason}"
        )


################################################################################
# Reading files


def _read_json_file(file: Path, cls: Type[_T]) -> _T:
    try:
        text = file.read_text(encoding="utf-8")
    except OSError as e:
        raise VerificationCacheError(file, e.strerror or str(e)) from e
    try:
        value: JsonValue = json.loads(text)
    except json.JSONDecodeError as e:
        raise VerificationCacheError(file, f"invalid JSON: {e}") from e
    try:
        return decode(cls, value)
    except DecodeError as e:
        raise VerificationCacheError(file, str(e)) from e


def read_property_plan_file(file: Path) -> PropertyPlan:
    """
    Reads a verification plan from a file.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(file, PropertyVerificationPlan).propertyPlan


################################################################################
# Results


class PropertyStatus(Enum):
    """The outcome of verifying or searching a property."""

    # The property was shown to be true.
    VERIFIED = "Verified"
    # The property was shown to be false.
    FALSIFIED = "Falsified"
    # The property was neither shown to be true nor to be false, e.g. because
    # the solver could not decide one of its queries, or because search did
    # not find a counterexample, which does not show that none exists.
    INCONCLUSIVE = "Inconclusive"
    # The property could not be decided because of a failure, e.g. of the
    # solver.
    ERRORED = "Errored"


def property_status(result: Optional[PropertyResult[Any]]) -> PropertyStatus:
    """The status of a property with the given result, which is `None` if it errored."""
    if result is None:
        return PropertyStatus.ERRORED
    if isinstance(result, Verified):
        return PropertyStatus.VERIFIED
    if isinstance(result, Falsified):
        return PropertyStatus.FALSIFIED
    assert isinstance(result, Inconclusive)
    return PropertyStatus.INCONCLUSIVE


################################################################################
# Caches


# The lock held while compiling into each folder, which is kept as long as it
# is in use.
_COMPILE_LOCKS: "WeakValueDictionary[Path, threading.Lock]" = WeakValueDictionary()
_COMPILE_LOCKS_LOCK = threading.Lock()

# How often to check for cancellation while waiting for a lock, in seconds.
_LOCK_POLL_INTERVAL = 0.05


def _compile_lock(folder: Path) -> threading.Lock:
    with _COMPILE_LOCKS_LOCK:
        return _COMPILE_LOCKS.setdefault(folder.resolve(), threading.Lock())


@dataclass(frozen=True)
class Cache:
    """
    A folder that may hold the output of compiling a specification for
    verification, for search, or for both, each of which is accessed through
    its own handle, a `VerificationCache` or `SearchCache`, which can only be
    created once the folder has been compiled for that backend.
    """

    folder: Path

    def is_cache(self) -> bool:
        """
        Whether the folder is a cache, although compiling into it may not have
        finished. Caches compiled by earlier versions have no marker.
        """
        return (self.folder / CACHE_MARKER_FILE_NAME).is_file() or any(
            self.is_compiled(backend) for backend in CacheBackend
        )

    @contextmanager
    def compiling(self, cancellation: Cancellation) -> Iterator[None]:
        """
        Ensures that nothing else in this process is compiling into the folder
        in the context, by waiting until it is finished.

        :raises Cancelled: if cancelled while waiting.
        """
        lock = _compile_lock(self.folder)
        while not lock.acquire(timeout=_LOCK_POLL_INTERVAL):
            cancellation.raise_if_cancelled()
        try:
            yield
        finally:
            lock.release()

    def index_path(self, backend: CacheBackend) -> Path:
        """The location of the index of a backend's output."""
        return self.folder / backend.index_file_name()

    def is_compiled(self, backend: CacheBackend) -> bool:
        """Whether the cache contains the output of compiling for the backend."""
        return self.index_path(backend).is_file()

    def verification(self) -> "Optional[VerificationCache]":
        """The output of compiling for verification, if there is any."""
        if self.is_compiled(CacheBackend.VERIFICATION):
            return VerificationCache(self)
        return None

    def search(self) -> "Optional[SearchCache]":
        """The output of compiling for search, if there is any."""
        if self.is_compiled(CacheBackend.SEARCH):
            return SearchCache(self)
        return None

    @property
    def networks_folder(self) -> Path:
        """
        The folder containing the networks that were converted to ONNX in
        order to be verified, which no backend owns, and so is kept when the
        cache is recompiled.
        """
        return self.folder / NETWORKS_FOLDER_NAME

    def property_folder(self, address: PropertyAddress) -> Path:
        """The folder that holds the files of a property."""
        name = "-".join(
            [address.propertyName, *(str(i) for i in reversed(address.propertyIndices))]
        )
        return self.folder / name


_Index = TypeVar("_Index", SpecificationCacheIndex, SearchCacheIndex)


@dataclass(frozen=True)
class BackendCache(ABC, Generic[_Index]):
    """
    The output of compiling a specification for a backend into a cache, which
    is checked to exist when the handle is created.

    :raises VerificationCacheError: if the cache has not been compiled for the
        backend.
    """

    cache: Cache
    backend: ClassVar[CacheBackend]

    def __post_init__(self) -> None:
        if not self.cache.is_compiled(self.backend):
            raise VerificationCacheError(
                self.index_path,
                f"it does not exist, so the folder has not been compiled for "
                f"{self.backend.value} (by `{self.backend.compile_function()}` "
                f"or `{self.backend.compile_command()}`)",
            )

    @classmethod
    def open(cls, folder: str | Path) -> Self:
        """
        The output of compiling for the backend in a folder.

        :raises VerificationCacheError: if the folder has not been compiled for
            the backend.
        """
        return cls(Cache(Path(folder)))

    @property
    def folder(self) -> Path:
        """The folder of the cache."""
        return self.cache.folder

    @property
    def index_path(self) -> Path:
        """The location of the index of the backend's output."""
        return self.cache.index_path(self.backend)

    @abstractmethod
    def read_index(self) -> _Index:
        """
        Reads the index of the backend's output.

        :raises VerificationCacheError: if it cannot be read or decoded.
        """

    def result_path(self, address: PropertyAddress) -> Path:
        """The location of the result of verifying or searching a property."""
        return self.cache.property_folder(address) / f"{self.backend.value}.vcl-result"

    def write_result(self, address: PropertyAddress, status: PropertyStatus) -> None:
        """Records the result of verifying or searching a property."""
        self.result_path(address).write_text(
            json.dumps({"status": status.value}), encoding="utf-8"
        )

    def read_result(self, address: PropertyAddress) -> Optional[PropertyStatus]:
        """
        The result of verifying or searching a property, as recorded in the
        cache, or `None` if it has not been verified or searched since it was
        compiled.

        :raises VerificationCacheError: if the result cannot be read or decoded.
        """
        file = self.result_path(address)
        try:
            text = file.read_text(encoding="utf-8")
        except FileNotFoundError:
            return None
        except OSError as e:
            raise VerificationCacheError(file, e.strerror or str(e)) from e
        try:
            value = json.loads(text)
            return PropertyStatus(value["status"])
        except (json.JSONDecodeError, TypeError, KeyError, ValueError) as e:
            raise VerificationCacheError(
                file,
                f"expected a JSON object with a valid 'status', but found {text!r}",
            ) from e

    def read_results(self) -> Dict[PropertyAddress, Optional[PropertyStatus]]:
        """
        The results of verifying or searching every individual property that
        was compiled for the backend, in the order in which they were compiled,
        each of which is `None` if it has not been verified or searched since
        it was compiled.

        :raises VerificationCacheError: if the index or a result cannot be read
            or decoded.
        """
        # Every result is read, so that an unreadable one is always reported.
        return {
            address: self.read_result(address)
            for _, tree in self.read_index().properties
            for address in multi_property_leaves(tree)
        }


@dataclass(frozen=True)
class VerificationCache(BackendCache[SpecificationCacheIndex]):
    """
    A specification compiled to queries in a cache, by
    `vehicle_lang.verification.compile_queries` or `vehicle compile queries`,
    ready to be verified. Use `VerificationCache.open` to open a cache that
    has already been compiled.
    """

    backend: ClassVar[CacheBackend] = CacheBackend.VERIFICATION

    def read_index(self) -> SpecificationCacheIndex:
        return _read_json_file(self.index_path, SpecificationCacheIndex)

    @property
    def witness_predicates_path(self) -> Path:
        """
        The location of the program containing the functions that check the
        results of the verifier for each query set.
        """
        return self.cache.folder / WITNESS_PREDICATES_FILE_NAME

    def read_witness_predicates(self) -> Program:
        """
        Reads the witness predicates.

        :raises VerificationCacheError: if they cannot be read or decoded.
        """
        return _read_json_file(self.witness_predicates_path, Program)

    def plan_path(self, address: PropertyAddress) -> Path:
        """The location of the verification plan for a property."""
        return self.cache.property_folder(address) / "plan.vcl-plan"

    def read_plan(self, address: PropertyAddress) -> PropertyPlan:
        """
        Reads the verification plan for a property.

        :raises VerificationCacheError: if it cannot be read or decoded.
        """
        return read_property_plan_file(self.plan_path(address))

    def query_path(self, address: QueryAddress) -> Path:
        """The location of the file containing a query."""
        folder = self.cache.property_folder(address.property)
        return folder / f"query{address.queryID}.txt"


@dataclass(frozen=True)
class SearchCache(BackendCache[SearchCacheIndex]):
    """
    A specification compiled for search in a cache, by
    `vehicle_lang.searching.compile_search` or `vehicle compile search`, ready
    to be searched. Use `SearchCache.open` to open a cache that has already
    been compiled.
    """

    backend: ClassVar[CacheBackend] = CacheBackend.SEARCH

    def read_index(self) -> SearchCacheIndex:
        return _read_json_file(self.index_path, SearchCacheIndex)

    @property
    def program_path(self) -> Path:
        """
        The location of the program containing the declarations searched for
        each property.
        """
        return self.cache.folder / SEARCH_PROGRAM_FILE_NAME

    def read_program(self) -> Main:
        """
        Reads the program containing the declarations searched for each
        property.

        :raises VerificationCacheError: if it cannot be read or decoded.
        """
        file = self.program_path
        program = _read_json_file(file, Program)
        if not isinstance(program, Main):
            raise VerificationCacheError(file, "expected a program of declarations")
        return program

    def tree_path(self, address: PropertyAddress) -> Path:
        """The location of the boolean tree of a property that is searched."""
        return self.cache.property_folder(address) / "search.vcl-search"

    def read_tree(self, address: PropertyAddress) -> BooleanTree:
        """
        Reads the boolean tree of a property that is searched.

        :raises VerificationCacheError: if it cannot be read or decoded.
        """
        return _read_json_file(self.tree_path(address), BooleanTree)
