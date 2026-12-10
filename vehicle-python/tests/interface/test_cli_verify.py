"""
Tests for the `vehicle verify` command, which is run by the Python
implementation, using `vnnlibTestSolver` to answer the queries.
"""

import os
import signal
import subprocess
import sys
import time
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple

import pytest

from vehicle_lang import session
from vehicle_lang.__main__ import find_command
from vehicle_lang.verify._cli import main

from ..config import HASKELL_GOLDEN_TESTS_PATH
from ..conftest import TestSolver
from .test_verify import (
    NETWORK,
    RULES,
    SLOW_RULES,
    SPEC,
    _running_solvers,
    _running_workers,
    _slow_spec,
    _wait_until_compiling,
)

################################################################################
# Finding the command


@pytest.mark.parametrize(
    "args, index",
    [
        (["verify", "-s", "spec.vcl"], 0),
        (["--json", "verify"], 1),
        (["--logging", "MaxDetail", "verify"], 2),
        (["--logging=MaxDetail", "verify"], 1),
        (["--no-warnings", "compile", "queries"], 1),
        (["--version"], None),
        ([], None),
    ],
)  # type: ignore[untyped-decorator]
def test_find_command(args: List[str], index: Optional[int]) -> None:
    assert find_command(args) == index


################################################################################
# Running the command


def _run(
    capsys: pytest.CaptureFixture[str], args: Sequence[str]
) -> Tuple[int, str, str]:
    exit_code = main(args)
    out, err = capsys.readouterr()
    return exit_code, out, err


def _args(test_solver: TestSolver, *extra: str) -> List[str]:
    return ["-s", str(SPEC), "-v", test_solver.executable, "-n", f"f:{NETWORK}", *extra]


def test_verify(test_solver: TestSolver, capsys: pytest.CaptureFixture[str]) -> None:
    test_solver.configure(RULES)
    exit_code, out, _ = _run(capsys, _args(test_solver))
    assert exit_code == 0
    assert out.startswith("Verifying properties:\n")
    assert "p!0: verified - vnnlibTestSolver found a witness\n      x: 0.5\n" in out
    assert "p!1: verified - vnnlibTestSolver proved no counterexample exists\n" in out
    assert "p: 2 verified\n" in out


def test_counterexample(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    # Ported from the `TestVerify` golden test of `windController`.
    test_solver.configure(
        [
            {
                "match": "*",
                "result": "sat",
                "assignments": {"controller_X": [0.2, 0.3], "controller_Y": [3.0]},
            }
        ]
    )
    # The input of the network is normalised in the specification.
    example = HASKELL_GOLDEN_TESTS_PATH / "specifications" / "windController"
    network = f"controller:{example / 'controller.onnx'}"
    args = [
        "-s",
        str(example / "spec.vcl"),
        "-v",
        test_solver.executable,
        "-n",
        network,
    ]
    exit_code, out, _ = _run(capsys, args)
    assert exit_code == 0
    # The first of the two queries gives a counterexample, which is mapped
    # back through `normalise`.
    assert "safe: falsified - vnnlibTestSolver found a counterexample\n" in out
    assert "x: [-2.4, -1.6]\n" in out


def test_witness_without_variables(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    # Ported from the `simple` golden test of `features/validate`.
    test_solver.configure(
        [{"match": "*", "result": "sat", "assignments": {"f_X": [0.0], "f_Y": [3.0]}}]
    )
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        "@network\nf : Tensor Real [1] -> Tensor Real [1]\n\n"
        "@property\ntrivial : Bool\ntrivial = f [0] ! 0 > 0\n"
    )
    cache = tmp_path / "cache"
    args = ["-s", str(spec), "-v", test_solver.executable, "-n", f"f:{NETWORK}"]
    exit_code, out, _ = _run(capsys, [*args, "--cache", str(cache)])
    assert exit_code == 0
    assert out.endswith("trivial: verified - vnnlibTestSolver found a witness\n")
    output = session.execute_command(["validate", "--cache", str(cache)])
    assert output is not None and "Status: verified" in output


def test_no_sat_print(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure(RULES)
    _, out, _ = _run(capsys, _args(test_solver, "--no-sat-print"))
    assert "vnnlibTestSolver found a witness\n" in out
    assert "x:" not in out


def test_timeout(test_solver: TestSolver, capsys: pytest.CaptureFixture[str]) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    exit_code, out, err = _run(capsys, _args(test_solver, "--timeout", "1"))
    assert exit_code == 0
    assert out.count("unknown - vnnlibTestSolver timed out\n") == 2
    # Timing out is not an error.
    assert err == ""


def test_solver_args(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    # Passed after the standard arguments, so here they set the timeout.
    _, out, _ = _run(capsys, _args(test_solver, "--solver-args", "--timeout 1"))
    assert out.count("unknown - vnnlibTestSolver timed out\n") == 2


def test_solver_error(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure(
        [{"match": "*", "result": "unsat", "exit_code": 2, "stderr": "out of cheese"}]
    )
    exit_code, out, err = _run(capsys, _args(test_solver))
    assert exit_code == 0
    assert out.count("unknown - vnnlibTestSolver errored\n") == 2
    assert err.startswith("Error: While verifying query 1 of property 'p!0': ")
    assert "out of cheese" in err


def test_cache(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    exit_code, out, _ = _run(capsys, _args(test_solver, "--cache", str(cache)))
    assert exit_code == 0
    output = session.execute_command(["validate", "--cache", str(cache)])
    assert output is not None and "Status: verified" in output
    # The compiled queries can be verified again.
    args = ["-s", str(cache), "-v", test_solver.executable]
    assert _run(capsys, args)[:2] == (0, out)


def test_properties(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        SPEC.read_text()
        + "\n@property\nq : Bool\nq = forall x . 0 <= x <= 1 => f x >= 0\n"
    )
    cache = tmp_path / "cache"
    args = ["-s", str(spec), "-v", test_solver.executable, "-n", f"f:{NETWORK}"]
    assert main([*args, "-y", "q", "--cache", str(cache)]) == 0
    assert (cache / "q.vcl-plan").exists()
    assert not (cache / "p-0.vcl-plan").exists()


def test_solver_not_found(capsys: pytest.CaptureFixture[str], tmp_path: Path) -> None:
    solver = tmp_path / "missing-solver"
    exit_code, out, err = _run(capsys, ["-s", str(SPEC), "-v", str(solver)])
    assert (exit_code, out) == (1, "")
    assert "Could not locate the solver" in err


def test_invalid_specification(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    exit_code, _, err = _run(
        capsys, ["-s", str(tmp_path), "-v", test_solver.executable]
    )
    assert exit_code == 1
    assert "is not valid" in err


def test_compile_error(test_solver: TestSolver) -> None:
    # No network is given. The error is printed by Vehicle.
    assert main(["-s", str(SPEC), "-v", test_solver.executable]) != 0


def test_invalid_arguments(capsys: pytest.CaptureFixture[str]) -> None:
    with pytest.raises(SystemExit) as info:
        main(["-s", str(SPEC), "-v", "solver", "--network", "f"])
    assert info.value.code == 1
    assert "not a colon-separated pair" in capsys.readouterr().err


################################################################################
# Running Vehicle


def _vehicle(
    *args: str, env: Optional[Dict[str, str]] = None
) -> "subprocess.Popen[str]":
    return subprocess.Popen(
        [sys.executable, "-m", "vehicle_lang", *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        env=env,
    )


def test_vehicle_verify(test_solver: TestSolver) -> None:
    test_solver.configure(RULES)
    # Global options may be given before or after the command.
    process = _vehicle("--no-warnings", "verify", *_args(test_solver), "--no-sat-print")
    out, err = process.communicate(timeout=60)
    assert process.returncode == 0, err
    assert out.startswith("Verifying properties:\n")
    assert "proved no counterexample exists" in out


def test_other_commands_run_by_haskell() -> None:
    process = _vehicle("--version")
    out, _ = process.communicate(timeout=60)
    assert process.returncode == 0
    assert out.strip() == session.check_output(["--version"])[1].strip()  # type: ignore[union-attr]


@pytest.mark.skipif(
    sys.platform != "linux", reason="Finds the solver's process in /proc"
)  # type: ignore[untyped-decorator]
def test_interrupt(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    process = _vehicle("verify", *_args(test_solver))
    deadline = time.monotonic() + 30
    while not _running_solvers():
        assert time.monotonic() < deadline, "the solver was not started"
        time.sleep(0.1)
    # As by Ctrl+C.
    os.kill(process.pid, signal.SIGINT)
    _, err = process.communicate(timeout=10)
    assert process.returncode == 130, err
    assert _running_solvers() == []


@pytest.mark.skipif(
    sys.platform != "linux", reason="Finds the worker's process in /proc"
)  # type: ignore[untyped-decorator]
def test_interrupt_during_compilation(test_solver: TestSolver, tmp_path: Path) -> None:
    # The temporary folder for the queries is made in `temporary`.
    temporary = tmp_path / "temporary"
    temporary.mkdir()
    spec = _slow_spec(tmp_path)
    process = _vehicle(
        "verify",
        "-s",
        str(spec),
        "-v",
        test_solver.executable,
        "-n",
        f"f:{NETWORK}",
        env={**os.environ, "TMPDIR": str(temporary)},
    )
    _wait_until_compiling(temporary)
    # As by Ctrl+C.
    os.kill(process.pid, signal.SIGINT)
    _, err = process.communicate(timeout=10)
    assert process.returncode == 130, err
    # Only Vehicle's file locks, which are shared with other runs, are left.
    assert [p.name for p in temporary.iterdir()] == ["vehicle-locks"]
    assert _running_workers() == []


def test_compile_error_reported(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    spec = HASKELL_GOLDEN_TESTS_PATH / "errors/linearity/quadraticInput/spec.vcl"
    logs = tmp_path / "logs.txt"
    exit_code, out, err = _run(
        capsys,
        [
            "-s",
            str(spec),
            "-v",
            test_solver.executable,
            "-n",
            f"f:{NETWORK}",
            "--logging=MinDetail",
            f"--redirect-logs={logs}",
        ],
    )
    assert exit_code == 1
    assert out == ""
    assert "non-linear" in err
    # The logs are written to the file given, rather than shown.
    assert logs.read_text() != ""
    assert logs.read_text() not in err
