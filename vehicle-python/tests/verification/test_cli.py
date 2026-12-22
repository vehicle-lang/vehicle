"""
Tests for the `vehicle verify` command, which is run by the Python
implementation, using `vnnlibTestSolver` to answer the queries.
"""

import os
import signal
import sys
import time
from pathlib import Path
from typing import Any, Dict, List, Sequence, Tuple

import pytest
from vehicle_lang.validation import validate
from vehicle_lang.verification._cli import main

from ..helpers.compile import FAKE_NETWORK, MULTIPROPERTY_SPEC
from ..helpers.paths import DATA_PATH
from ..helpers.process import start_vehicle
from ..helpers.solvers import SLOW_RULES, TestSolver, running_solvers
from ..helpers.verification import RULES

################################################################################
# Running the command


def _run(
    capsys: pytest.CaptureFixture[str], args: Sequence[str]
) -> Tuple[int, str, str]:
    exit_code = main(args)
    out, err = capsys.readouterr()
    return exit_code, out, err


def _args(test_solver: TestSolver, *extra: str) -> List[str]:
    return [
        "-s",
        str(MULTIPROPERTY_SPEC),
        "-v",
        test_solver.executable,
        "-n",
        f"f:{FAKE_NETWORK}",
        *extra,
    ]


# The rules for the solver are those used by the tests of the API, in
# `test_verify.py`, which test what each answer means. These test how the
# command's arguments are passed on, and how its results are printed.
SLOW: List[Dict[str, Any]] = [{"match": "*", "result": "unsat", "delay_seconds": 2}]


@pytest.mark.parametrize(
    "rules, extra_args, out, err",
    [
        pytest.param(
            RULES,
            [],
            "Verifying properties:\n"
            "  p!0: verified - vnnlibTestSolver found a witness\n"
            "      x: 0.5\n"
            "  p!1: verified - vnnlibTestSolver proved no counterexample exists\n"
            "  p: 2 verified\n",
            "",
            id="verified",
        ),
        pytest.param(
            RULES,
            ["--no-sat-print"],
            "Verifying properties:\n"
            "  p!0: verified - vnnlibTestSolver found a witness\n"
            "  p!1: verified - vnnlibTestSolver proved no counterexample exists\n"
            "  p: 2 verified\n",
            "",
            id="no-sat-print",
        ),
        # Timing out is not an error.
        pytest.param(
            SLOW,
            ["--timeout", "1"],
            "Verifying properties:\n"
            "  p!0: unknown - vnnlibTestSolver timed out\n"
            "  p!1: unknown - vnnlibTestSolver timed out\n"
            "  p: 2 unknown\n",
            "",
            id="timeout",
        ),
        # Passed after the standard arguments, so here they set the timeout.
        pytest.param(
            SLOW,
            ["--solver-args", "--timeout 1"],
            "Verifying properties:\n"
            "  p!0: unknown - vnnlibTestSolver timed out\n"
            "  p!1: unknown - vnnlibTestSolver timed out\n"
            "  p: 2 unknown\n",
            "",
            id="solver-args",
        ),
        # Each error is printed, and the properties are still reported.
        pytest.param(
            [
                {
                    "match": "*",
                    "result": "unsat",
                    "exit_code": 2,
                    "stderr": "out of cheese",
                }
            ],
            [],
            "Verifying properties:\n"
            "  p!0: unknown - vnnlibTestSolver errored\n"
            "  p!1: unknown - vnnlibTestSolver errored\n"
            "  p: 2 unknown\n",
            "Error: While verifying query 1 of property 'p!0': "
            "The solver failed with exit code 2.\n\n"
            "Its output was:\n\n  out of cheese\n",
            id="solver-error",
        ),
    ],
)  # type: ignore[untyped-decorator]
def test_output(
    test_solver: TestSolver,
    capsys: pytest.CaptureFixture[str],
    rules: List[Dict[str, Any]],
    extra_args: List[str],
    out: str,
    err: str,
) -> None:
    """
    The output for the answers given by `rules`. `err` is the start of what is
    printed to stderr, which goes on to give paths that differ between runs.
    """
    test_solver.configure(rules)
    exit_code, actual_out, actual_err = _run(capsys, _args(test_solver, *extra_args))
    assert (exit_code, actual_out) == (0, out)
    if err:
        assert actual_err.startswith(err)
    else:
        assert actual_err == ""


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
    network = f"controller:{FAKE_NETWORK}"
    args = [
        "-s",
        str(DATA_PATH / "test_wind_controller.vcl"),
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


def test_unknown(test_solver: TestSolver, capsys: pytest.CaptureFixture[str]) -> None:
    test_solver.configure([{"match": "*", "result": "unknown"}])
    exit_code, out, err = _run(capsys, _args(test_solver))
    assert exit_code == 0
    assert out == (
        "Verifying properties:\n"
        "  p!0: unknown - vnnlibTestSolver could not decide whether a witness exists\n"
        "  p!1: unknown - vnnlibTestSolver could not decide whether a counterexample exists\n"
        "  p: 2 unknown\n"
    )
    assert err == ""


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
    args = ["-s", str(spec), "-v", test_solver.executable, "-n", f"f:{FAKE_NETWORK}"]
    exit_code, out, _ = _run(capsys, [*args, "--cache", str(cache)])
    assert exit_code == 0
    assert out.endswith("trivial: verified - vnnlibTestSolver found a witness\n")
    assert validate(cache)


def test_multiple_quantifiers(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    def sat(query: int, x: float) -> Dict[str, Any]:
        assignments = {"f_X": [x], "f_Y": [9.0]}
        match = f"p-query{query}.txt"
        return {"match": match, "result": "sat", "assignments": assignments}

    test_solver.configure([sat(1, 0.5), sat(3, 5.5), {"match": "*", "result": "unsat"}])
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        "@network\nf : Real -> Real\n\n"
        "@property\np : Bool\n"
        "p = (exists x . 0 < x < 1 and f x >= 1) and\n"
        "  (forall x . 0 < x < 1 => f x <= 2) and\n"
        "  (exists x . 5 < x < 6 and f x >= 3) and\n"
        "  (forall x . 0 < x < 1 => f x <= 4)\n"
    )
    args = ["-s", str(spec), "-v", test_solver.executable, "-n", f"f:{FAKE_NETWORK}"]
    _, out, _ = _run(capsys, args)
    assert out == (
        "Verifying properties:\n"
        "  p: verified - decided by 4 sub-properties\n"
        "    vnnlibTestSolver found a witness\n"
        "      x: 0.5\n"
        "    vnnlibTestSolver found a witness\n"
        "      x: 5.5\n"
        "    vnnlibTestSolver proved no counterexample exists for 2 sub-properties\n"
    )


def test_cache(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str], tmp_path: Path
) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    exit_code, out, _ = _run(capsys, _args(test_solver, "--cache", str(cache)))
    assert exit_code == 0
    assert validate(cache)
    # The compiled queries can be verified again.
    args = ["-s", str(cache), "-v", test_solver.executable]
    assert _run(capsys, args)[:2] == (0, out)


def test_properties(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        MULTIPROPERTY_SPEC.read_text()
        + "\n@property\nq : Bool\nq = forall x . 0 <= x <= 1 => f x >= 0\n"
    )
    cache = tmp_path / "cache"
    args = ["-s", str(spec), "-v", test_solver.executable, "-n", f"f:{FAKE_NETWORK}"]
    assert main([*args, "-y", "q", "--cache", str(cache)]) == 0
    assert (cache / "q.vcl-plan").exists()
    assert not (cache / "p-0.vcl-plan").exists()


def test_solver_not_found(capsys: pytest.CaptureFixture[str], tmp_path: Path) -> None:
    solver = tmp_path / "missing-solver"
    exit_code, out, err = _run(
        capsys, ["-s", str(MULTIPROPERTY_SPEC), "-v", str(solver)]
    )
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
    assert main(["-s", str(MULTIPROPERTY_SPEC), "-v", test_solver.executable]) != 0


def test_invalid_arguments(capsys: pytest.CaptureFixture[str]) -> None:
    with pytest.raises(SystemExit) as info:
        main(["-s", str(MULTIPROPERTY_SPEC), "-v", "solver", "--network", "f"])
    assert info.value.code == 1
    assert "not a colon-separated pair" in capsys.readouterr().err


################################################################################
# Running Vehicle


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_vehicle_verify(test_solver: TestSolver) -> None:
    test_solver.configure(RULES)
    # Global options may be given before or after the command.
    process = start_vehicle(
        "--no-warnings", "verify", *_args(test_solver), "--no-sat-print"
    )
    out, err = process.communicate(timeout=60)
    assert process.returncode == 0, err
    assert out.startswith("Verifying properties:\n")
    assert "proved no counterexample exists" in out


@pytest.mark.slow  # type: ignore[untyped-decorator]
@pytest.mark.skipif(
    sys.platform != "linux", reason="Finds the solver's process in /proc"
)  # type: ignore[untyped-decorator]
def test_interrupt(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    process = start_vehicle("verify", *_args(test_solver))
    deadline = time.monotonic() + 30
    while not running_solvers():
        assert time.monotonic() < deadline, "the solver was not started"
        time.sleep(0.1)
    # As by Ctrl+C.
    os.kill(process.pid, signal.SIGINT)
    _, err = process.communicate(timeout=10)
    assert process.returncode == 130, err
    assert running_solvers() == []
