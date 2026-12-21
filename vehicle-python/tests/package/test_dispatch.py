"""
Tests for the `vehicle` executable's choice of whether a command is run by the
Python implementation or by the Haskell one.
"""

from typing import List, Optional

import pytest
from vehicle_lang.__main__ import find_command
from vehicle_lang.common.compiler.bindings import session

from ..helpers.process import run_vehicle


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


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_other_commands_run_by_haskell() -> None:
    process = run_vehicle("--version")
    assert process.returncode == 0
    assert process.stdout.strip() == session.check_output(["--version"])[1].strip()  # type: ignore[union-attr]
