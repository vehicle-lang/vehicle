"""Compiling specifications to verification caches."""

import shutil
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable, Mapping, Optional

from vehicle_lang.verification._verify import compile_queries_raising_errors
from vehicle_lang.verification._vnnlib import VNNLibSolver

from .paths import DATA_PATH

# A file that Vehicle accepts as a network, as it does not read networks when
# compiling queries.
FAKE_NETWORK = DATA_PATH / "fake.onnx"

# A specification with a network `f` and two properties, `p!0`, which holds if
# the first of its two queries is satisfiable, and `p!1`, which holds if its
# only query is not.
MULTIPROPERTY_SPEC = DATA_PATH / "test_multiproperty.vcl"


def compile_queries(
    specification: Path,
    cache: Path,
    networks: Mapping[str, Path],
    declarations: Optional[Iterable[str]] = None,
) -> Path:
    """Compiles the specification to VNN-LIB queries in a verification cache."""
    compile_queries_raising_errors(
        specification,
        cache,
        VNNLibSolver.query_format,
        declarations,
        networks,
        datasets={},
        parameters={},
    )
    return cache


@dataclass(frozen=True)
class CompiledSpecification:
    """A specification and its network, and the cache they are compiled to."""

    specification: Path
    network: Path
    cache: Path

    def recompile(self, cache: Path) -> None:
        compile_queries(self.specification, cache, {"f": self.network})


def compile_specification(folder: Path, source: str) -> CompiledSpecification:
    """
    Writes the specification, whose only network is `f`, and a copy of the fake
    network into the folder, and compiles them to a verification cache there.
    Copying the network lets a test alter or remove it.
    """
    specification = folder / "spec.vcl"
    specification.write_text(source, encoding="utf-8")
    network = folder / "net.onnx"
    shutil.copy(FAKE_NETWORK, network)
    compiled = CompiledSpecification(specification, network, folder / "cache")
    compiled.recompile(compiled.cache)
    return compiled
