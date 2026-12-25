"""
Tests for `Specification`, which compiles a specification into a cache that it
manages, and verifies, searches and exports it.
"""

from pathlib import Path
from typing import Any, Literal, cast

import pytest
import vehicle_lang._specification
from vehicle_lang import Specification, SpecificationNotVerifiedError
from vehicle_lang.backend import BackendName
from vehicle_lang.common.progress import PropertyAddress
from vehicle_lang.exporting import ITP
from vehicle_lang.searching import SearchCache
from vehicle_lang.validation import PropertyStatus, validate
from vehicle_lang.verification import (
    InvalidSelectorError,
    SolverNotFoundError,
    VerificationCache,
)

from ..helpers.compile import MULTIPROPERTY_SPEC
from ..helpers.frameworks import Framework
from ..helpers.networks import HALF_NETWORK
from ..helpers.paths import DATA_PATH
from ..helpers.solvers import TestSolver
from ..helpers.verification import P0, P1, RULES

NETWORKS = {"f": HALF_NETWORK}

# A specification with a single property, which holds if its only query is
# unsatisfiable. Unlike `MULTIPROPERTY_SPEC`, it can be exported to Agda.
BOUNDED_SPEC = """\
network f:
  input x:
    type = Real
  output y:
    type = Real

property bounded:
  type = Bool
  definition = forall x . 0 <= x <= 1 => f x <= 1
"""

# A specification that search finds a witness for `p[0]` of, with the identity
# as `f`, but not for `p[1]`, as none exists.
SEARCH_SPEC = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

bounds : Vector Real 2
bounds = [0.5, 5]

property p:
  type = Vector Bool 2
  definition = foreach i . exists x . 0 <= x <= 1 and f [x] ! 0 >= bounds ! i
"""


def _onnx(
    cache: Path, specification: Path = MULTIPROPERTY_SPEC
) -> Specification[Literal["onnx"]]:
    return Specification(specification, backend="onnx", cache=cache)


def _bounded(folder: Path) -> Specification[Literal["onnx"]]:
    file = folder / "bounded.vcl"
    file.write_text(BOUNDED_SPEC)
    return _onnx(folder / "cache", file)


################################################################################
# The cache


def test_default_cache(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setattr(vehicle_lang._specification, "VEHICLE_PATH", tmp_path)
    for folder in ["a", "b"]:
        (tmp_path / folder).mkdir()
        (tmp_path / folder / "spec.vcl").write_text("")
    a = Specification(tmp_path / "a" / "spec.vcl", backend="onnx")
    b = Specification(tmp_path / "b" / "spec.vcl", backend="onnx")
    # The cache is determined by the absolute path of the specification, so
    # specifications with the same name in different folders do not share one.
    assert a.cache.parent == b.cache.parent == tmp_path / "caches"
    assert a.cache.name.startswith("spec-") and b.cache.name.startswith("spec-")
    assert a.cache != b.cache
    again = Specification(tmp_path / "a" / "spec.vcl", backend="onnx")
    assert again.cache == a.cache


def test_relative_paths(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.chdir(tmp_path)
    spec = Specification("spec.vcl", backend="onnx", cache="cache")
    assert spec.path == tmp_path / "spec.vcl"
    assert spec.cache == tmp_path / "cache"


################################################################################
# The backend


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "name",
    [
        "onnx",
        pytest.param("pytorch", marks=pytest.mark.requires_torch),
        pytest.param("tensorflow", marks=pytest.mark.requires_tensorflow),
    ],
)
def test_backend(name: BackendName) -> None:
    assert Specification("spec.vcl", backend=name).backend == name


def test_unknown_backend() -> None:
    # The type checker rejects this call, but untyped code can make it.
    with pytest.raises(ValueError, match="Unknown backend 'jax', expected one of"):
        Specification("spec.vcl", backend=cast(Any, "jax"))


################################################################################
# Verifying and exporting


def test_verify(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    spec = _onnx(tmp_path / "cache")
    list(spec.verify(solver=test_solver.executable, networks=NETWORKS))
    cache = VerificationCache.open(spec.cache)
    assert cache.read_results() == {
        P0: PropertyStatus.VERIFIED,
        P1: PropertyStatus.VERIFIED,
    }
    assert validate(cache)


def test_verify_select(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    spec = _onnx(tmp_path / "cache")
    solver = test_solver.executable
    list(spec.verify(solver=solver, networks=NETWORKS, select=["p[1]"]))
    # The whole specification is compiled, so it is not yet verified.
    cache = VerificationCache.open(spec.cache)
    assert cache.read_results() == {P0: None, P1: PropertyStatus.VERIFIED}
    with pytest.raises(SpecificationNotVerifiedError):
        spec.export(ITP.Agda)


def test_select_malformed(tmp_path: Path) -> None:
    # Raised by the call, before the specification is compiled.
    with pytest.raises(InvalidSelectorError):
        _onnx(tmp_path / "cache").verify(solver="solver", select=["p["])
    assert not (tmp_path / "cache").exists()


def test_verify_and_export(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure([{"match": "*", "result": "unsat"}])
    spec = _bounded(tmp_path)
    with pytest.raises(SpecificationNotVerifiedError, match="not all of its"):
        spec.export(ITP.Agda)
    list(spec.verify(solver=test_solver.executable, networks=NETWORKS))
    code = spec.export(ITP.Agda)
    assert code is not None and "bounded" in code


def test_export_falsified(test_solver: TestSolver, tmp_path: Path) -> None:
    # No witness exists for `p[0]`, so it is falsified.
    test_solver.configure([{"match": "*", "result": "unsat"}])
    spec = _onnx(tmp_path / "cache")
    list(spec.verify(solver=test_solver.executable, networks=NETWORKS))
    assert VerificationCache.open(spec.cache).read_results()[P0] == (
        PropertyStatus.FALSIFIED
    )
    with pytest.raises(SpecificationNotVerifiedError):
        spec.export(ITP.Agda)


def test_export_as_assumptions(tmp_path: Path) -> None:
    code = _bounded(tmp_path).export_as_assumptions(ITP.Agda, networks=NETWORKS)
    assert code is not None and "bounded" in code


def test_verify_errors_raised_when_iterated(tmp_path: Path) -> None:
    cache = tmp_path / "cache"
    run = _onnx(cache).verify(solver=tmp_path / "missing", networks=NETWORKS)
    with pytest.raises(SolverNotFoundError):
        list(run)
    # The solver is found before the specification is compiled.
    assert not cache.exists()


################################################################################
# Training and searching


def test_generate_loss_functions(framework: Framework, tmp_path: Path) -> None:
    spec = Specification(
        DATA_PATH / "test_bounded.vcl", backend=framework.name, cache=tmp_path
    )
    assert spec.generate_loss_functions().keys() == {"bounded"}


def test_search(framework: Framework, tmp_path: Path) -> None:
    file = tmp_path / "spec.vcl"
    file.write_text(SEARCH_SPEC)
    spec = Specification(file, backend=framework.name, cache=tmp_path / "cache")
    list(spec.search(networks={"f": lambda x: x}))
    assert SearchCache.open(spec.cache).read_results() == {
        PropertyAddress("p", (0,)): PropertyStatus.VERIFIED,
        PropertyAddress("p", (1,)): PropertyStatus.INCONCLUSIVE,
    }


def test_search_select(framework: Framework, tmp_path: Path) -> None:
    file = tmp_path / "spec.vcl"
    file.write_text(SEARCH_SPEC)
    spec = Specification(file, backend=framework.name, cache=tmp_path / "cache")
    list(spec.search(networks={"f": lambda x: x}, select=["p[0]"]))
    assert SearchCache.open(spec.cache).read_results() == {
        PropertyAddress("p", (0,)): PropertyStatus.VERIFIED,
        PropertyAddress("p", (1,)): None,
    }


def test_optimising_requires_optimisation_backend(tmp_path: Path) -> None:
    # The type checker rejects these calls, but untyped code can make them.
    spec = cast(Any, _onnx(tmp_path / "cache"))
    with pytest.raises(TypeError, match="ONNX backend, as it cannot optimise"):
        spec.generate_loss_functions()
    with pytest.raises(TypeError, match="ONNX backend, as it cannot optimise"):
        spec.search()


def test_search_num_restarts(framework: Framework, tmp_path: Path) -> None:
    spec = Specification(
        MULTIPROPERTY_SPEC, backend=framework.name, cache=tmp_path / "cache"
    )
    with pytest.raises(ValueError, match="num_restarts must be at least 1"):
        spec.search(num_restarts=0)
