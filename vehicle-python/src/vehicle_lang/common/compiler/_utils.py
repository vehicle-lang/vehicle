import contextlib
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import Any, Generator, List, Mapping, Optional, Sequence

from typing_extensions import TypeAlias

from .typing import DeclarationName, DifferentiableLogic

_StrTemporaryDirectory: TypeAlias = TemporaryDirectory[str]

__all__: List[str] = [
    "TemporaryFile",
    "merge_parameters",
    "temporary_files",
]


class TemporaryFile:
    path: Path

    def __init__(
        self, dir: _StrTemporaryDirectory, name: str, *, encoding: str = "utf8"
    ):
        self.path = Path(dir.name) / name
        self.encoding = encoding

    def read_text(self) -> Optional[str]:
        if self.path.exists():
            contents = self.path.read_text(encoding=self.encoding).strip()
            if contents == "":
                return None
            else:
                return contents
        else:
            return None

    def cleanup(self) -> None:
        if self.path.exists():
            self.path.unlink()

    def __str__(self) -> str:
        return str(self.path)


@contextlib.contextmanager
def temporary_files(
    *names: str,
    prefix: Optional[str] = None,
    suffix: Optional[str] = None,
) -> Generator[Sequence[TemporaryFile], None, None]:
    dir = TemporaryDirectory(prefix=prefix, suffix=suffix)
    files: dict[str, TemporaryFile] = {}
    try:
        for name in names:
            files[name] = TemporaryFile(dir, name)
        yield tuple(files.values())
    finally:
        for name, file in files.items():
            try:
                file.cleanup()
            except Exception:
                pass  # Ignore cleanup errors
        try:
            dir.cleanup()
        except Exception:
            pass  # Ignore cleanup errors


def merge_parameters(
    logic: DifferentiableLogic, parameters: Mapping[DeclarationName, Any]
) -> dict[DeclarationName, Any]:
    """
    Combines the values of the parameters provided directly with those provided
    when creating the logic, which must not contradict each other.
    """
    merged = dict(parameters)
    for name, value in logic._vehicle_parameters().items():
        if name in merged and merged[name] != value:
            raise ValueError(
                f"Contradictory values {merged[name]!r} and {value!r} were provided "
                f"for the parameter {name!r} by `parameters` and by the logic."
            )
        merged[name] = value
    return merged
