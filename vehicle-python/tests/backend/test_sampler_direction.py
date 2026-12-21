"""A default sampler must descend the lambda it is given.

The search approximates an infimum of the lambda, so both backends have to move
against the gradient. With `num_steps` steps of `range / num_steps` from any
starting point in the bounds, a monotone lambda is driven to the low end, which
makes the expected value exact rather than approximate.
"""

from ..helpers.frameworks import Framework

BOUNDS = (0.0, 1.0)
STEPS = 5


def test_sampler_descends_the_lambda(framework: Framework) -> None:
    sampler = framework.default_sampler(num_samples=3, num_steps=STEPS, seed=0)
    losses = sampler.get_loss(
        (),
        framework.tensor(BOUNDS[0]),
        framework.tensor(BOUNDS[1]),
        lambda x: x,
    )
    assert framework.all(abs(losses) < 1e-6)
