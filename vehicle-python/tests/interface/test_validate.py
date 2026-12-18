"""
Tests for `vehicle validate`, which checks whether the properties in a
verification cache have been verified and whether that verification still
holds.
"""

import shutil
import subprocess
import sys
from pathlib import Path
from typing import Tuple

import pytest
from vehicle_lang.common._cache import property_result_path
from vehicle_lang.common._validate import (
    AlteredResourcesError,
    MissingResourcesError,
    VerificationCacheError,
    validate,
)
from vehicle_lang.common._validate._cli import main
from vehicle_lang.common.error import VehicleUserError
from vehicle_lang.compiler._haskell.verification import PropertyAddress
from vehicle_lang.compiler.bindings import session

from ..config import HASKELL_GOLDEN_TESTS_PATH, PYTHON_TEST_SPECS_PATH

P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))


def _compile(tmp_path: Path) -> Tuple[Path, Path, Path]:
    """
    Compiles a specification with two properties, `p!0` and `p!1`, to a
    verification cache, and returns the specification, network and cache.
    """
    spec = tmp_path / "spec.vcl"
    shutil.copy(PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl", spec)
    network = tmp_path / "net.onnx"
    shutil.copy(PYTHON_TEST_SPECS_PATH / "fake.onnx", network)
    cache = tmp_path / "cache"
    _compile_to(spec, network, cache)
    return spec, network, cache


def _compile_to(spec: Path, network: Path, cache: Path) -> None:
    session.execute_command(
        [
            "--json",
            "compile",
            "queries",
            "--format",
            "VNNLibQueries",
            "--specification",
            str(spec),
            "--network",
            f"f:{network}",
            "--output",
            str(cache),
        ]
    )


def _record(cache: Path, address: PropertyAddress, verified: bool) -> None:
    """Records the result of a property, as `vehicle verify` does."""
    property_result_path(cache, address).write_text(str(verified), encoding="utf-8")


@pytest.fixture  # type: ignore[untyped-decorator]
def verified_cache(tmp_path: Path) -> Tuple[Path, Path, Path]:
    spec, network, cache = _compile(tmp_path)
    _record(cache, P0, True)
    _record(cache, P1, True)
    return spec, network, cache


################################################################################
# Validating a cache


def test_verified(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, _, cache = verified_cache
    assert validate(cache)
    assert validate(str(cache))


def test_unverified(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, _, cache = verified_cache
    _record(cache, P1, False)
    assert not validate(cache)


def test_not_yet_verified(tmp_path: Path) -> None:
    # Only compiled, so the properties have no results.
    _, _, cache = _compile(tmp_path)
    assert not validate(cache)


def test_recompiled(verified_cache: Tuple[Path, Path, Path]) -> None:
    # Recompiling into the cache must remove the results of the previous
    # verification, as they are not results for the new queries (#1498).
    spec, network, cache = verified_cache
    extra = cache / "extra.txt"
    extra.write_text("")
    _compile_to(spec, network, cache)
    assert not validate(cache)
    assert not property_result_path(cache, P0).exists()
    assert not extra.exists()


def test_compile_to_empty_folder(tmp_path: Path) -> None:
    spec, network, _ = _compile(tmp_path)
    cache = tmp_path / "empty"
    cache.mkdir()
    _compile_to(spec, network, cache)
    assert not validate(cache)


def test_compile_to_non_cache_folder(tmp_path: Path) -> None:
    # A non-empty folder that is not a verification cache is not deleted.
    spec, network, _ = _compile(tmp_path)
    folder = tmp_path / "folder"
    folder.mkdir()
    file = folder / "file.txt"
    file.write_text("contents")
    with pytest.raises(VehicleUserError, match="not a verification cache"):
        _compile_to(spec, network, folder)
    assert file.read_text() == "contents"


def test_missing_network(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, network, cache = verified_cache
    network.unlink()
    with pytest.raises(MissingResourcesError) as info:
        validate(cache)
    [resource] = info.value.resources
    assert (resource.name, Path(resource.filePath)) == ("f", network)


def test_altered_network(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, network, cache = verified_cache
    network.write_text("FAKE CHANGED ONNX NETWORK\n")
    with pytest.raises(AlteredResourcesError) as info:
        validate(cache)
    assert [r.name for r in info.value.resources] == ["f"]


def test_missing_reported_before_altered(
    verified_cache: Tuple[Path, Path, Path],
) -> None:
    spec, network, cache = verified_cache
    spec.write_text(spec.read_text() + "\n")
    network.unlink()
    with pytest.raises(MissingResourcesError) as info:
        validate(cache)
    assert [r.name for r in info.value.resources] == ["f"]


def test_invalid_result(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, _, cache = verified_cache
    property_result_path(cache, P0).write_text("Maybe", encoding="utf-8")
    with pytest.raises(VerificationCacheError, match="found 'Maybe'"):
        validate(cache)


def test_no_cache(tmp_path: Path) -> None:
    with pytest.raises(VerificationCacheError, match=r"\.vcl-cache-index"):
        validate(tmp_path)


################################################################################
# Running the command


def _run(capsys: pytest.CaptureFixture[str], *args: str) -> Tuple[int, str, str]:
    exit_code = main(args)
    out, err = capsys.readouterr()
    return exit_code, out, err


def test_cli_statuses(
    verified_cache: Tuple[Path, Path, Path], capsys: pytest.CaptureFixture[str]
) -> None:
    _, _, cache = verified_cache
    assert _run(capsys, "--cache", str(cache)) == (0, "Status: verified\n", "")
    _record(cache, P1, False)
    # As the status is given by the output, the exit code is 0.
    assert _run(capsys, "-c", str(cache)) == (0, "Status: unverified\n", "")


def test_cli_missing_network(
    verified_cache: Tuple[Path, Path, Path], capsys: pytest.CaptureFixture[str]
) -> None:
    # Ported from the `missingNetwork` golden test of `errors/validate`.
    _, network, cache = verified_cache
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
    verified_cache: Tuple[Path, Path, Path], capsys: pytest.CaptureFixture[str]
) -> None:
    # Ported from the `alteredNetwork` golden test of `errors/validate`.
    _, network, cache = verified_cache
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


def _vehicle(*args: str) -> "subprocess.CompletedProcess[str]":
    return subprocess.run(
        [sys.executable, "-m", "vehicle_lang", *args],
        capture_output=True,
        text=True,
        timeout=60,
    )


def test_vehicle_validate(verified_cache: Tuple[Path, Path, Path]) -> None:
    _, _, cache = verified_cache
    # As the Agda and Rocq libraries run it.
    process = _vehicle("validate", f"--cache={cache}")
    assert (process.returncode, process.stdout) == (0, "Status: verified\n")
    # The global options that only affect compilation are not accepted.
    process = _vehicle("--no-warnings", "validate", "-c", str(cache))
    assert process.returncode == 1
    assert "unrecognized arguments: --no-warnings" in process.stderr
