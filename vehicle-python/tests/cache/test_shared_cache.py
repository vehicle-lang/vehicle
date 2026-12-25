"""
Tests for caches that hold the output of compiling a specification both for
verification and for search, and the results of both.
"""

from pathlib import Path
from typing import List

import pytest
from vehicle_lang.common import (
    DL2DifferentiableLogic,
    QLLAdditiveDifferentiableLogic,
)
from vehicle_lang.common._cache import Cache, CacheBackend, VerificationCache
from vehicle_lang.common.progress import ProgressEvent, PropertyAddress
from vehicle_lang.searching import SearchCache, compile_search, search
from vehicle_lang.validation import (
    PropertyStatus,
    VerificationCacheError,
    validate,
)
from vehicle_lang.verification._execute import execute_verification
from vehicle_lang.verification._solver import Unsatisfiable

from ..helpers.compile import compile_specification
from ..helpers.frameworks import Framework
from ..helpers.solvers import AcceptingChecker, FakeSolver

# With the identity as `f`, search finds a witness for `p[0]`, but not for
# `p[1]`, as none exists.
SPEC = """\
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

P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))

VERIFIED = PropertyStatus.VERIFIED
FALSIFIED = PropertyStatus.FALSIFIED
INCONCLUSIVE = PropertyStatus.INCONCLUSIVE


def _search(
    framework: Framework, specification: Path, cache: Path
) -> List[ProgressEvent]:
    """Compiles the specification for search into the cache, and searches it."""
    return _search_cache(framework, compile_search(specification, cache))


def _search_cache(framework: Framework, cache: SearchCache) -> List[ProgressEvent]:
    framework.seed(0)
    return list(search(cache, backend=framework.backend(), networks={"f": lambda x: x}))


def _write_spec(folder: Path) -> Path:
    specification = folder / "spec.vcl"
    specification.write_text(SPEC, encoding="utf-8")
    return specification


def test_search_into_cache(framework: Framework, tmp_path: Path) -> None:
    specification = _write_spec(tmp_path)
    cache = tmp_path / "cache"
    _search(framework, specification, cache)
    assert Cache(cache).is_compiled(CacheBackend.SEARCH)
    assert not Cache(cache).is_compiled(CacheBackend.VERIFICATION)
    assert SearchCache.open(cache).tree_path(P0).is_file()
    assert SearchCache.open(cache).read_results() == {P0: VERIFIED, P1: INCONCLUSIVE}


def test_search_existing_cache(framework: Framework, tmp_path: Path) -> None:
    """Tests searching a cache that the specification was compiled into."""
    specification = _write_spec(tmp_path)
    cache = tmp_path / "cache"
    compiled = compile_search(specification, cache, logic=DL2DifferentiableLogic())
    assert compiled.read_results() == {P0: None, P1: None}
    _search_cache(framework, SearchCache.open(cache))
    assert compiled.read_results()[P0] == VERIFIED


def test_search_contradicting_inlined_parameter(
    framework: Framework, tmp_path: Path
) -> None:
    """
    Tests that the value of a parameter of the logic, which is inlined when
    compiling, cannot be contradicted when searching.
    """
    cache = compile_search(
        _write_spec(tmp_path),
        tmp_path / "cache",
        logic=QLLAdditiveDifferentiableLogic(qllTemperature=1),
    )
    run = search(
        cache,
        backend=framework.backend(),
        networks={"f": lambda x: x},
        parameters={"qllTemperature": 2},
    )
    with pytest.raises(ValueError, match="'qllTemperature'.*inlined"):
        list(run)
    # The same value does not contradict it.
    run = search(
        cache,
        backend=framework.backend(),
        networks={"f": lambda x: x},
        parameters={"qllTemperature": 1},
    )
    assert list(run)


def test_verification_and_search(framework: Framework, tmp_path: Path) -> None:
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    # The solver is fake, and finds no witness for either property.
    list(
        execute_verification(
            VerificationCache.open(cache),
            FakeSolver(default=Unsatisfiable()),
            AcceptingChecker(),
        )
    )
    _search(framework, compiled.specification, cache)
    # The results of each backend are kept separately.
    assert VerificationCache.open(cache).read_results() == {
        P0: FALSIFIED,
        P1: FALSIFIED,
    }
    assert SearchCache.open(cache).read_results() == {P0: VERIFIED, P1: INCONCLUSIVE}
    # The results of search are not used to validate the cache.
    assert not validate(VerificationCache.open(cache))


def test_recompile_for_verification(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that compiling for verification replaces only the output and results
    of verification.
    """
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    list(
        execute_verification(
            VerificationCache.open(cache),
            FakeSolver(default=Unsatisfiable()),
            AcceptingChecker(),
        )
    )
    _search(framework, compiled.specification, cache)
    compiled.recompile(cache)
    assert VerificationCache.open(cache).read_results() == {P0: None, P1: None}
    assert SearchCache.open(cache).read_results() == {P0: VERIFIED, P1: INCONCLUSIVE}


def test_recompile_for_search(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that compiling for search replaces only the output and results of
    search, including those of properties that are no longer compiled.
    """
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    _search(framework, compiled.specification, cache)
    list(
        execute_verification(
            VerificationCache.open(cache),
            FakeSolver(default=Unsatisfiable()),
            AcceptingChecker(),
        )
    )
    compile_search(compiled.specification, cache, logic=DL2DifferentiableLogic())
    assert SearchCache.open(cache).read_results() == {P0: None, P1: None}
    assert VerificationCache.open(cache).read_results() == {
        P0: FALSIFIED,
        P1: FALSIFIED,
    }
    assert VerificationCache.open(cache).plan_path(P0).is_file()


def test_not_compiled_for_search(tmp_path: Path) -> None:
    with pytest.raises(VerificationCacheError, match=r"\.vcl-search-index"):
        SearchCache.open(tmp_path)
