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
from vehicle_lang.common._cache import (
    is_search_cache,
    is_verification_cache,
    property_plan_path,
    search_tree_path,
)
from vehicle_lang.common.progress import ProgressEvent, PropertyAddress
from vehicle_lang.searching import InvalidSpecificationError, search
from vehicle_lang.searching._prepare import compile_search_into_cache
from vehicle_lang.validation import (
    PropertyResults,
    PropertyStatus,
    VerificationCacheError,
    read_results,
    validate,
)
from vehicle_lang.verification._execute import execute_verification
from vehicle_lang.verification._solver import Unsatisfiable

from ..helpers.compile import compile_specification
from ..helpers.frameworks import Framework
from ..helpers.solvers import FakeSolver

# With the identity as `f`, search finds a witness for `p!0`, but not for
# `p!1`, as none exists.
SPEC = """\
@network
f : Tensor Real [1] -> Tensor Real [1]

bounds : Vector Real 2
bounds = [0.5, 5]

@property
p : Vector Bool 2
p = foreach i . exists x . 0 <= x <= 1 and f [x] ! 0 >= bounds ! i
"""

P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))

VERIFIED = PropertyStatus.VERIFIED
FALSIFIED = PropertyStatus.FALSIFIED
INCONCLUSIVE = PropertyStatus.INCONCLUSIVE


def _search(
    framework: Framework, specification: Path, cache: Path | None = None
) -> List[ProgressEvent]:
    framework.seed(0)
    events = search(
        specification,
        backend=framework.backend(),
        networks={"f": lambda x: x},
        cache=cache,
    )
    return list(events)


def _write_spec(folder: Path) -> Path:
    specification = folder / "spec.vcl"
    specification.write_text(SPEC, encoding="utf-8")
    return specification


def test_search_into_cache(framework: Framework, tmp_path: Path) -> None:
    specification = _write_spec(tmp_path)
    cache = tmp_path / "cache"
    _search(framework, specification, cache)
    assert is_search_cache(cache)
    assert not is_verification_cache(cache)
    assert search_tree_path(cache, P0).is_file()
    assert read_results(cache) == {
        P0: PropertyResults(None, VERIFIED),
        P1: PropertyResults(None, INCONCLUSIVE),
    }


def test_search_existing_cache(framework: Framework, tmp_path: Path) -> None:
    """Tests searching a cache that the specification was compiled into."""
    specification = _write_spec(tmp_path)
    cache = tmp_path / "cache"
    compile_search_into_cache(
        specification, cache, logic=DL2DifferentiableLogic(), declarations=()
    )
    assert read_results(cache) == {
        P0: PropertyResults(None, None),
        P1: PropertyResults(None, None),
    }
    _search(framework, cache)
    assert read_results(cache)[P0] == PropertyResults(None, VERIFIED)


def test_search_cache_with_other_logic(framework: Framework, tmp_path: Path) -> None:
    specification = _write_spec(tmp_path)
    cache = tmp_path / "cache"
    _search(framework, specification, cache)
    with pytest.raises(ValueError, match="with the logic DL2Loss, not QLLAdditive"):
        events = search(
            cache,
            backend=framework.backend(),
            logic=QLLAdditiveDifferentiableLogic(),
            networks={"f": lambda x: x},
        )
        list(events)


def test_search_without_cache(framework: Framework, tmp_path: Path) -> None:
    """Tests that a search without a cache does not leave a cache behind."""
    specification = _write_spec(tmp_path)
    _search(framework, specification)
    assert not any(path.is_dir() for path in tmp_path.iterdir())


def test_verification_and_search(framework: Framework, tmp_path: Path) -> None:
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    # The solver is fake, and finds no witness for either property.
    list(execute_verification(cache, FakeSolver(default=Unsatisfiable())))
    _search(framework, compiled.specification, cache)
    results = read_results(cache)
    assert results == {
        P0: PropertyResults(FALSIFIED, VERIFIED),
        P1: PropertyResults(FALSIFIED, INCONCLUSIVE),
    }
    assert results[P0].inconsistent()
    assert not results[P1].inconsistent()
    # The results of search are not used to validate the cache.
    assert not validate(cache)


def test_recompile_for_verification(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that compiling for verification replaces only the output and results
    of verification.
    """
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    list(execute_verification(cache, FakeSolver(default=Unsatisfiable())))
    _search(framework, compiled.specification, cache)
    compiled.recompile(cache)
    assert read_results(cache) == {
        P0: PropertyResults(None, VERIFIED),
        P1: PropertyResults(None, INCONCLUSIVE),
    }


def test_recompile_for_search(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that compiling for search replaces only the output and results of
    search, including those of properties that are no longer compiled.
    """
    compiled = compile_specification(tmp_path, SPEC)
    cache = compiled.cache
    _search(framework, compiled.specification, cache)
    list(execute_verification(cache, FakeSolver(default=Unsatisfiable())))
    compile_search_into_cache(
        compiled.specification,
        cache,
        logic=DL2DifferentiableLogic(),
        declarations=(),
    )
    assert read_results(cache) == {
        P0: PropertyResults(FALSIFIED, None),
        P1: PropertyResults(FALSIFIED, None),
    }
    assert property_plan_path(cache, P0).is_file()


def test_different_specifications(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that the results of the backends are not combined if they were
    compiled from different versions of the specification.
    """
    compiled = compile_specification(tmp_path, SPEC)
    compiled.specification.write_text(SPEC + "\n-- A change\n", encoding="utf-8")
    _search(framework, compiled.specification, compiled.cache)
    with pytest.raises(VerificationCacheError, match="different versions"):
        read_results(compiled.cache)


def test_empty_cache(tmp_path: Path) -> None:
    with pytest.raises(VerificationCacheError, match="does not contain the output"):
        read_results(tmp_path)


def test_invalid_specification(framework: Framework, tmp_path: Path) -> None:
    with pytest.raises(InvalidSpecificationError, match=r"\.vcl-search-index"):
        _search(framework, tmp_path)
