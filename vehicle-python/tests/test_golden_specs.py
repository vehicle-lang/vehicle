"""Tests for golden spec files that should load and compile successfully."""

from pathlib import Path

import pytest
import vehicle_lang.backend.abstract as loss
import vehicle_lang.common as vcl
from vehicle_lang.training import load_loss_functions

from .config import HASKELL_GOLDEN_TESTS_PATH

GOLDEN_SPECS_BASE = HASKELL_GOLDEN_TESTS_PATH / "specifications"

GOLDEN_SPEC_FILES = [
    GOLDEN_SPECS_BASE / "reachability" / "spec.vcl",
    GOLDEN_SPECS_BASE / "monotonicity" / "spec.vcl",
    GOLDEN_SPECS_BASE / "windController" / "spec.vcl",
]


@pytest.mark.parametrize("spec_path", GOLDEN_SPEC_FILES)  # type: ignore[untyped-decorator]
def test_golden_spec_load(spec_path: Path) -> None:
    """Test that golden specs can be loaded into AST."""
    loss.load_ast(spec_path, target=vcl.DL2DifferentiableLogic())


@pytest.mark.parametrize("spec_path", GOLDEN_SPEC_FILES)  # type: ignore[untyped-decorator]
def test_golden_spec_tensorflow_compile(spec_path: Path) -> None:
    """Test that golden specs compile to TensorFlow."""
    loss_tf = pytest.importorskip(
        "vehicle_lang.backend.tensorflow",
        reason="vehicle_lang[tensorflow] extra is not installed",
    )
    output = load_loss_functions(
        spec_path,
        backend=loss_tf.TensorFlowBackend(),
        logic=vcl.DL2DifferentiableLogic(),
    )

    assert isinstance(output, dict)
    # Should have at least the spec's main property/function
    user_declarations = [k for k in output.keys() if not k.startswith("__")]
    assert len(user_declarations) > 0


@pytest.mark.parametrize("spec_path", GOLDEN_SPEC_FILES)  # type: ignore[untyped-decorator]
def test_golden_spec_pytorch_compile(spec_path: Path) -> None:
    """Test that golden specs compile to PyTorch."""
    loss_pt = pytest.importorskip(
        "vehicle_lang.backend.pytorch",
        reason="vehicle_lang[pytorch] extra is not installed",
    )
    output = load_loss_functions(
        spec_path,
        backend=loss_pt.PyTorchBackend(),
        logic=vcl.DL2DifferentiableLogic(),
    )

    assert isinstance(output, dict)
    # Should have at least the spec's main property/function
    user_declarations = [k for k in output.keys() if not k.startswith("__")]
    assert len(user_declarations) > 0
