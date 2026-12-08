"""
Tests for the `vehicle verify` command, which is run by the Python
implementation, using `vnnlibTestSolver` to answer the queries.
"""

import os
import signal
import subprocess
import sys
import time
from fractions import Fraction
from pathlib import Path
from typing import List, Optional, Sequence, Tuple

import pytest

from vehicle_lang import session
from vehicle_lang.__main__ import find_command
from vehicle_lang._ast.common import DenseTensor
from vehicle_lang.verify._cli import (
    JSON_NOT_SUPPORTED,
    _progress_bar,
    _Summary,
    _summary_text,
    _witness_lines,
    main,
    show_double,
)
from vehicle_lang.verify._reconstruct import Witness

from ..config import HASKELL_GOLDEN_TESTS_PATH
from ..conftest import TestSolver
from .test_verify import NETWORK, RULES, SLOW_RULES, SPEC, _running_solvers

GREEN_TICK = "\x1b[92m🗸\x1b[m"
YELLOW_QUESTION = "\x1b[93m?\x1b[m"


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
# Formatting


@pytest.mark.parametrize(
    "value, text",
    [
        (Fraction(7, 8), "0.875"),
        (Fraction(5), "5.0"),
        (Fraction(0), "0.0"),
        (Fraction(1, 10), "0.1"),
        (Fraction(-12, 5), "-2.4"),
        (Fraction(1, 20), "5.0e-2"),
        (Fraction(1, 10**10), "1.0e-10"),
        (Fraction(9999999), "9999999.0"),
        (Fraction(10**7), "1.0e7"),
        (Fraction(24691357, 2), "1.23456785e7"),
        (Fraction("1799.988667"), "1799.988667"),
        (Fraction("0.059998124016"), "5.9998124016e-2"),
        (Fraction("3.09999732192"), "3.09999732192"),
    ],
)  # type: ignore[untyped-decorator]
def test_show_double(value: Fraction, text: str) -> None:
    assert show_double(value) == text


@pytest.mark.parametrize(
    "prefix, done, total, bar",
    [
        (
            "  safe",
            1,
            2,
            "  safe [=============================>.............................] 1/2 queries",
        ),
        (
            "  p",
            0,
            1,
            "  p [..............................................................] 0/1 queries",
        ),
        (
            "  p",
            1,
            1,
            "  p [==============================================================] 1/1 queries",
        ),
        (
            "  t",
            0,
            0,
            "  t [..............................................................] 0/0 queries",
        ),
    ],
)  # type: ignore[untyped-decorator]
def test_progress_bar(prefix: str, done: int, total: int, bar: str) -> None:
    assert _progress_bar(prefix, done, total) == bar


def test_summary() -> None:
    summary = _Summary()
    summary.counts.update({"falsified": 1, "timed-out": 1, "errored": 1})
    assert _summary_text("ps", summary) == (
        "ps:\n"
        "    verified:  0/3\n"
        "    falsified: 1/3\n"
        "    timed-out: 1/3\n"
        "    errored:   1/3\n"
    )
    # Not printed for a single property.
    assert _summary_text("p", _Summary()) == ""


def test_witness_lines() -> None:
    witness: Witness = {
        "x": {
            "a": DenseTensor((), (Fraction(1, 5),)),
            "b": DenseTensor((), (Fraction(1, 5),)),
        },
        "y": DenseTensor((2, 2), tuple(Fraction(i) for i in range(4))),
        "z": DenseTensor((), (Fraction(3, 2),)),
    }
    assert _witness_lines(witness) == [
        "x:",
        "  { a = 0.2",
        "  , b = 0.2",
        "  }",
        "y: [ [ 0.0, 1.0 ], [ 2.0, 3.0 ] ]",
        "z: 1.5",
    ]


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
    # `p!0` has two queries, but only the first is needed.
    assert out == (
        "Verifying properties:\n"
        + _progress_bar("  p!0", 0, 2)
        + "\r"
        + _progress_bar("  p!0", 1, 2)
        + "\r\n"
        + f"    result: {GREEN_TICK} - vnnlibTestSolver found a witness\n"
        + "      x: 0.5\n"
        + _progress_bar("  p!1", 0, 1)
        + "\r"
        + _progress_bar("  p!1", 1, 1)
        + "\n"
        + f"    result: {GREEN_TICK} - vnnlibTestSolver proved no counterexample exists\n"
        + "p:\n"
        + "    verified:  2/2\n"
        + "    falsified: 0/2\n"
        + "    timed-out: 0/2\n"
        + "    errored:   0/2\n"
    )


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
    assert out == (
        "Verifying properties:\n"
        + _progress_bar("  safe", 0, 2)
        + "\r"
        + _progress_bar("  safe", 1, 2)
        + "\r\n"
        + "    result: \x1b[91m✗\x1b[m - vnnlibTestSolver found a counterexample\n"
        + "      x: [ -2.4, -1.6 ]\n"
    )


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
    # The witness has no variables, which leaves an empty line.
    assert out.endswith(
        f"    result: {GREEN_TICK} - vnnlibTestSolver found a witness\n      \n"
    )
    output = session.execute_command(["validate", "--cache", str(cache)])
    assert output is not None and "Status: verified" in output


def test_no_sat_print(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure(RULES)
    _, out, _ = _run(capsys, _args(test_solver, "--no-sat-print"))
    assert "vnnlibTestSolver found a witness\n" in out
    assert "x: 0.5" not in out


def test_timeout(test_solver: TestSolver, capsys: pytest.CaptureFixture[str]) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    exit_code, out, err = _run(capsys, _args(test_solver, "--timeout", "1"))
    assert exit_code == 0
    assert (
        out.count(f"    result: {YELLOW_QUESTION} - vnnlibTestSolver timed out\n") == 2
    )
    assert "    timed-out: 2/2\n" in out
    # Timing out is not an error.
    assert err == ""


def test_solver_args(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    # Passed after the standard arguments, so here they set the timeout.
    _, out, _ = _run(capsys, _args(test_solver, "--solver-args", "--timeout 1"))
    assert "    timed-out: 2/2\n" in out


def test_solver_error(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure(
        [{"match": "*", "result": "unsat", "exit_code": 2, "stderr": "out of cheese"}]
    )
    exit_code, out, err = _run(capsys, _args(test_solver))
    assert exit_code == 0
    assert f"    result: {YELLOW_QUESTION} - vnnlibTestSolver errored\n" in out
    assert "    errored:   2/2\n" in out
    assert err.startswith("\nError: While verifying query 1 of property 'p!0': ")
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


def test_json_not_supported(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    assert _run(capsys, _args(test_solver, "--json")) == (
        1,
        "",
        JSON_NOT_SUPPORTED + "\n",
    )


def test_solver_not_found(capsys: pytest.CaptureFixture[str], tmp_path: Path) -> None:
    solver = tmp_path / "missing-solver"
    exit_code, out, err = _run(capsys, ["-s", str(SPEC), "-v", str(solver)])
    assert (exit_code, out) == (1, "")
    assert err == (
        "Could not locate the solver either at the location:\n"
        f"  {solver}\n"
        "or as an executable named "
        f"'{solver}' on the system PATH.\n"
        "Please either provide the path to the solver or add it to the PATH "
        "environment variable.\n"
    )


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


def _vehicle(*args: str) -> "subprocess.Popen[str]":
    return subprocess.Popen(
        [sys.executable, "-m", "vehicle_lang", *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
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
