"""Tests for how the declarations of a specification are loaded into Python."""

import pytest
import vehicle_lang.common as vcl
from vehicle_lang import VehicleUserError
from vehicle_lang.searching import search
from vehicle_lang.training import load_loss_functions

from ..config import PYTHON_TEST_SPECS_PATH
from ..helpers.frameworks import Framework

BOUNDED = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
KEYWORDS = PYTHON_TEST_SPECS_PATH / "test_python_keyword.vcl"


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


def test_search_python_keyword_names(framework: Framework) -> None:
    results = search(
        KEYWORDS, backend=framework.backend(), networks={"lambda": lambda x: x + 5.0}
    )
    [samples] = results["pass"]
    assert len(samples) == 1 and "x" in samples[0]


def test_search_missing_network(framework: Framework) -> None:
    with pytest.raises(VehicleUserError, match="network 'network'.*`networks`"):
        search(BOUNDED, backend=framework.backend())
