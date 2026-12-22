"""Test that the default samplers cope with a variable the domain leaves unbounded."""

from typing import Any, List

import pytest

from ..helpers.frameworks import Framework


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "lower,upper",
    [
        (float("-inf"), float("inf")),
        (float("-inf"), 1.0),
        (0.0, float("inf")),
    ],
)
def test_sampler_handles_unbounded_variables(
    framework: Framework, lower: float, upper: float
) -> None:
    sampler = framework.default_sampler(num_samples=4, num_steps=3, seed=0)

    seen: List[Any] = []

    def search(x: Any) -> Any:
        seen.append(x)
        return x[0] * 2.0

    losses = sampler.get_loss(
        [1], framework.tensor([lower]), framework.tensor([upper]), search
    )

    assert framework.is_finite(losses), "sampled losses must be finite"
    for point in seen:
        assert framework.is_finite(point), "sampled points must be finite"
        assert framework.all(point >= lower) and framework.all(point <= upper)

    initial = sampler.initial_point(
        [1], framework.tensor([lower]), framework.tensor([upper])
    )
    assert framework.is_finite(initial), "initial points must be finite"
    assert framework.all(initial >= lower) and framework.all(initial <= upper)
