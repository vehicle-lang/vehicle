"""Tests for how the declarations of a specification are loaded into Python."""

from pathlib import Path

import pytest
import vehicle_lang.common as vcl
from vehicle_lang import VehicleUserError
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH
from ..helpers.progress import counterexample_values, property_results
from ..helpers.searching import compile_and_search

BOUNDED = DATA_PATH / "test_bounded.vcl"
KEYWORDS = DATA_PATH / "test_python_keyword.vcl"


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "logic",
    [
        vcl.DL2DifferentiableLogic(),
        vcl.QLLAdditiveDifferentiableLogic(qllTemperature=1),
    ],
)
def test_load_returns_only_specification_declarations(
    framework: Framework, logic: vcl.DifferentiableLogic
) -> None:
    declarations = load_loss_functions(
        BOUNDED, backend=framework.backend(), logic=logic
    )
    assert declarations.keys() == {"bounded"}


def test_load_python_keyword_names(framework: Framework) -> None:
    declarations = load_loss_functions(KEYWORDS, backend=framework.backend())
    assert declarations.keys() == {"pass"}
    assert float(declarations["pass"](lambda x: x)) <= 0.0


def test_search_python_keyword_names(framework: Framework, tmp_path: Path) -> None:
    events = compile_and_search(
        KEYWORDS,
        tmp_path / "cache",
        backend=framework.backend(),
        networks={"lambda": lambda x: x + 5.0},
    )
    values = counterexample_values(property_results(list(events))["pass"])
    assert set(values) == {"x"}


def test_search_missing_network(framework: Framework, tmp_path: Path) -> None:
    with pytest.raises(
        VehicleUserError, match="network 'network'\nFix: provide it via `networks`"
    ):
        list(
            compile_and_search(BOUNDED, tmp_path / "cache", backend=framework.backend())
        )
