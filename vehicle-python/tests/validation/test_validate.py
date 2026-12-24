"""
Tests for `vehicle validate`, which checks whether the properties in a
verification cache have been verified and whether that verification still
holds.
"""

import shutil
from pathlib import Path
from typing import Tuple

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common._cache import VerificationCache
from vehicle_lang.validation import (
    AlteredResourcesError,
    VerificationCacheError,
    validate,
)
from vehicle_lang.validation._cli import main

from ..helpers.compile import (
    MULTIPROPERTY_SPEC,
    CompiledSpecification,
    compile_specification,
)
from ..helpers.paths import HASKELL_GOLDEN_TESTS_PATH
from ..helpers.process import run_vehicle
from ..helpers.verification import P0, P1, record_result


def _compile(tmp_path: Path) -> CompiledSpecification:
    """Compiles a specification with two properties, `p[0]` and `p[1]`."""
    return compile_specification(tmp_path, MULTIPROPERTY_SPEC.read_text())


@pytest.fixture  # type: ignore[untyped-decorator]
def verified_cache(tmp_path: Path) -> CompiledSpecification:
    compiled = _compile(tmp_path)
    record_result(compiled.cache, P0, True)
    record_result(compiled.cache, P1, True)
    return compiled


################################################################################
# Validating a cache


def test_verified(verified_cache: CompiledSpecification) -> None:
    cache = verified_cache.cache
    assert validate(VerificationCache.open(cache))
    assert validate(VerificationCache.open(str(cache)))


def test_unverified(verified_cache: CompiledSpecification) -> None:
    cache = verified_cache.cache
    record_result(cache, P1, False)
    assert not validate(VerificationCache.open(cache))


def test_not_yet_verified(tmp_path: Path) -> None:
    # Only compiled, so the properties have no results.
    cache = _compile(tmp_path).cache
    assert not validate(VerificationCache.open(cache))


def test_recompiled(verified_cache: CompiledSpecification) -> None:
    # Recompiling into the cache must remove the results of the previous
    # verification, as they are not results for the new queries (#1498).
    cache = verified_cache.cache
    extra = cache / "extra.txt"
    extra.write_text("")
    verified_cache.recompile(cache)
    assert not validate(VerificationCache.open(cache))
    assert not VerificationCache.open(cache).result_path(P0).exists()
    # Files in the cache that Vehicle did not write are kept.
    assert extra.exists()


def test_compile_to_empty_folder(tmp_path: Path) -> None:
    compiled = _compile(tmp_path)
    cache = tmp_path / "empty"
    cache.mkdir()
    compiled.recompile(cache)
    assert not validate(VerificationCache.open(cache))


def test_compile_to_non_cache_folder(tmp_path: Path) -> None:
    # A non-empty folder that is not a verification cache is not deleted.
    compiled = _compile(tmp_path)
    folder = tmp_path / "folder"
    folder.mkdir()
    file = folder / "file.txt"
    file.write_text("contents")
    with pytest.raises(VehicleUserError, match="is not a cache"):
        compiled.recompile(folder)
    assert file.read_text() == "contents"


def test_resources_checked(verified_cache: CompiledSpecification) -> None:
    # The checks themselves are tested in `cache/test_verification_cache.py`.
    network, cache = verified_cache.network, verified_cache.cache
    network.write_text("FAKE CHANGED ONNX NETWORK\n")
    with pytest.raises(AlteredResourcesError) as info:
        validate(VerificationCache.open(cache))
    assert [r.name for r in info.value.resources] == ["f"]


def test_invalid_result(verified_cache: CompiledSpecification) -> None:
    cache = verified_cache.cache
    result = VerificationCache.open(cache).result_path(P0)
    result.write_text("Maybe", encoding="utf-8")
    with pytest.raises(VerificationCacheError, match="found 'Maybe'"):
        validate(VerificationCache.open(cache))


def test_no_cache(tmp_path: Path) -> None:
    with pytest.raises(VerificationCacheError, match=r"\.vcl-cache-index"):
        validate(VerificationCache.open(tmp_path))


################################################################################
# Running the command


def _run(capsys: pytest.CaptureFixture[str], *args: str) -> Tuple[int, str, str]:
    exit_code = main(args)
    out, err = capsys.readouterr()
    return exit_code, out, err


def test_cli_statuses(
    verified_cache: CompiledSpecification, capsys: pytest.CaptureFixture[str]
) -> None:
    cache = verified_cache.cache
    assert _run(capsys, "--cache", str(cache)) == (0, "Status: verified\n", "")
    record_result(cache, P1, False)
    # As the status is given by the output, the exit code is 0.
    assert _run(capsys, "-c", str(cache)) == (0, "Status: unverified\n", "")


def test_cli_missing_network(
    verified_cache: CompiledSpecification, capsys: pytest.CaptureFixture[str]
) -> None:
    # Ported from the `missingNetwork` golden test of `errors/validate`.
    network, cache = verified_cache.network, verified_cache.cache
    contents = network.read_bytes()
    network.unlink()
    exit_code, out, _ = _run(capsys, "--cache", str(cache))
    assert exit_code == 0
    assert out == (
        "Status: unknown\n\n"
        f"The following resources cannot be found:\n\n  f ({network})\n\n"
        "To fix this problem, either move the missing files back to the "
        "location above or use Vehicle to re-compile the specification with "
        "the new location.\n"
    )
    network.write_bytes(contents)
    assert _run(capsys, "--cache", str(cache))[1] == "Status: verified\n"


def test_cli_altered_network(
    verified_cache: CompiledSpecification, capsys: pytest.CaptureFixture[str]
) -> None:
    # Ported from the `alteredNetwork` golden test of `errors/validate`.
    network, cache = verified_cache.network, verified_cache.cache
    network.write_text("FAKE CHANGED ONNX NETWORK\n")
    exit_code, out, _ = _run(capsys, "--cache", str(cache))
    assert exit_code == 0
    assert out == (
        "Status: unknown\n\n"
        "The following resources have been altered since verification was "
        f"last run:\n\n  f ({network})\n\n"
        "To fix this problem, use Vehicle to re-verify the specification.\n"
    )


def test_cli_unreadable_cache(
    capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    exit_code, out, err = _run(capsys, "--cache", str(tmp_path))
    assert (exit_code, out) == (1, "")
    assert err.startswith("Unable to read the verification cache file")


def test_cli_invalid_arguments(capsys: pytest.CaptureFixture[str]) -> None:
    with pytest.raises(SystemExit) as info:
        main([])
    assert info.value.code == 1
    assert "-c/--cache" in capsys.readouterr().err


ANDGATE = HASKELL_GOLDEN_TESTS_PATH / "specifications" / "andGate"


@pytest.mark.parametrize(
    "golden, cache",
    [
        ("ValidateVerified", "Marabou.queries"),
        ("ValidateUnverified", "Unverified.queries"),
    ],
)  # type: ignore[untyped-decorator]
def test_itp_outputs(
    golden: str,
    cache: str,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """
    The checks of the interactive theorem provers' proofs that use a
    verification cache, in `scripts/check-itp-goldens`, run them with a mock
    `vehicle` whose output is that of `vehicle validate` in the golden file
    `<golden>.out.golden` in `andGate`. This checks that the golden file is
    still the output of `vehicle validate`, for the prepared cache in the
    folder `<cache>`, whose resources are given by relative paths.
    """
    for file in ["spec.vcl", "fake.onnx"]:
        shutil.copy(ANDGATE / file, tmp_path / file)
    shutil.copytree(ANDGATE / cache, tmp_path / cache)
    monkeypatch.chdir(tmp_path)
    exit_code, out, err = _run(capsys, f"--cache={cache}")
    assert (exit_code, err) == (0, "")
    expected = (ANDGATE / f"{golden}.out.golden").read_text(encoding="utf-8")
    assert out == expected


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_vehicle_validate(verified_cache: CompiledSpecification) -> None:
    cache = verified_cache.cache
    # As the Agda and Rocq libraries run it.
    process = run_vehicle("validate", f"--cache={cache}")
    assert (process.returncode, process.stdout) == (0, "Status: verified\n")
    # The global options that only affect compilation are not accepted.
    process = run_vehicle("--no-warnings", "validate", "-c", str(cache))
    assert process.returncode == 1
    assert "unrecognized arguments: --no-warnings" in process.stderr
