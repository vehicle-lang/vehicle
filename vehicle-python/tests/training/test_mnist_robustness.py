"""Tests the loss of the MNIST robustness specification, which uses indices.

The perturbation is sampled only at zero, and the classifier scores the label 0
highest for every image, so the loss is that of whether the classifier advises
the label of each image in the dataset.
"""

from typing import Any

import pytest
from vehicle_lang.common import DL2DifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH

MNIST_ROBUSTNESS = DATA_PATH / "test_mnist_robustness.vcl"


def test_mnist_robustness(framework: Framework) -> None:
    zero = framework.tensor([[0.0] * 28] * 28)
    robust = load_loss_functions(
        MNIST_ROBUSTNESS,
        backend=framework.backend(),
        logic=DL2DifferentiableLogic(),
        samplers={"perturbation": framework.fixed_points_sampler([zero])},
    )["robust"]

    def classifier(image: Any) -> Any:
        return framework.tensor([1.0] + [0.0] * 9)

    image = framework.tensor([[0.5] * 28] * 28)
    loss = robust(
        n=2,
        classifier=classifier,
        # A parameter that is passed to the loss function, rather than inlined,
        # may be a Python number.
        epsilon=0.01,
        trainingImages=(image, image),
        trainingLabels=(0, 1),
    )

    # The classifier advises label 0. It does not advise label 1, as under DL2
    # `x > y` has loss `max(0, y - x)`, so the score 0 of label 1 being greater
    # than the score 1 of label 0 has loss 1.
    assert framework.to_python(loss) == pytest.approx([0.0, 1.0])
