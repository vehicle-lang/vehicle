"""Test rejection of empty sampling domains (lower > upper)"""

from typing import Any

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH

SPEC_PATH = DATA_PATH / "test_empty_sampling_domain.vcl"


def test_empty_sampling_domain_rejection(framework: Framework) -> None:
    """An empty domain is rejected before the sampler's `_get_loss_and_input()` is invoked."""

    class FailingSampler(framework.Sampler):  # type: ignore[name-defined,misc]
        def initial_point(self, dims: Any, lower_bound: Any, upper_bound: Any) -> Any:
            raise AssertionError("initial_point() should not be called when training.")

        def _get_loss_and_input(
            self,
            dims: Any,
            lower_bound: Any,
            upper_bound: Any,
            search_lambda: Any,
        ) -> Any:
            raise AssertionError(
                "_get_loss_and_input() should not be called with an empty domain."
            )

    declarations = load_loss_functions(
        SPEC_PATH,
        backend=framework.backend(),
        logic=vcl.DL2DifferentiableLogic(),
        samplers={"x": FailingSampler()},
    )

    # An identity network is sufficient while testing domain validation.
    def network(x: Any) -> Any:
        return x[None]

    # The empty sampling domain (1, -1) should be rejected.
    with pytest.raises(framework.empty_domain_error, match="Empty sampling domain"):
        declarations["p"](network, framework.tensor(1.0), framework.tensor(-1.0))
