"""
Tests for checking the witnesses found by the solver with the ONNX networks
given to it, when the networks are given as networks of the library of the
backend, or as files containing them, using `vnnlibTestSolver` to answer the queries.
"""

from pathlib import Path
from typing import Any, Dict, List

import onnx
import pytest
from vehicle_lang.backend import Backend
from vehicle_lang.backend.onnx.reference import ONNXReferenceBackend
from vehicle_lang.common.progress import (
    ProgressEvent,
    PropertyFinish,
    QueryError,
)
from vehicle_lang.common.progress._events import command_line
from vehicle_lang.validation import validate
from vehicle_lang.verification import (
    OutputFolderNotAVerificationCacheError,
    UnknownNetworkShapeError,
    UnsupportedNetworkError,
    VerificationCache,
    WitnessNotCheckable,
    WitnessRejected,
    compile_queries,
    verify,
)
from vehicle_lang.verification._cli import main

from ..helpers.compile import MULTIPROPERTY_SPEC
from ..helpers.networks import HALF_NETWORK, affine_network
from ..helpers.paths import DATA_PATH
from ..helpers.solvers import TestSolver
from ..helpers.verification import P1, RULES

ONNX = ONNXReferenceBackend()

BATCHED_MULTIPLE_INPUTS_NETWORK = DATA_PATH / "test_batched_multiple_inputs_network.vcl"

# Rules under which the solver finds the counterexample `x = 0.5` to `p[1]`,
# i.e. `f 0.5 > 1`, which is not a counterexample for `HALF_NETWORK`, as
# `f 0.5 = 0.25`. The rules cannot tell the first query of `p[1]` apart from
# that of `p[0]`, which is also given `x = 0.5`, but that is a witness for
# `p[0]`, as `f 0.5 >= 0`.
WRONG_COUNTEREXAMPLE: List[Dict[str, Any]] = [
    {
        "match": "query1.txt",
        "result": "sat",
        "assignments": {"f_X": [0.5], "f_Y": [3.0]},
    },
    {"match": "*", "result": "unsat"},
]


def _compile_and_verify(
    test_solver: TestSolver,
    specification: Path,
    cache: Path,
    backend: Backend[Any] = ONNX,
    **kwargs: Any,
) -> List[ProgressEvent]:
    """Compiles the specification to the cache, and verifies it."""
    compiled = compile_queries(
        specification,
        cache,
        backend=backend,
        **kwargs,
    )
    return list(verify(compiled, solver=test_solver.executable))


def _query_errors(events: List[ProgressEvent]) -> Dict[str, QueryError]:
    return {
        str(event.query_address.property): event
        for event in events
        if isinstance(event, QueryError)
    }


def _finished(events: List[ProgressEvent]) -> List[str]:
    return [
        str(event.property_address)
        for event in events
        if isinstance(event, PropertyFinish)
    ]


################################################################################
# Checking witnesses


def test_wrong_witness_rejected(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(WRONG_COUNTEREXAMPLE)
    cache = tmp_path / "cache"
    events = _compile_and_verify(
        test_solver, MULTIPROPERTY_SPEC, cache, networks={"f": HALF_NETWORK}
    )
    # `p[1]` is left undecided, and the error takes the place of its result.
    errors = _query_errors(events)
    assert set(errors) == {str(P1)}
    failure = errors[str(P1)].failure
    assert isinstance(failure, WitnessRejected)
    assert [name for name, _ in failure.values] == ["x"]
    assert "x = 1/2" in str(failure)
    assert command_line((test_solver.executable, "verify")) in str(failure)
    assert _finished(events) == ["p[0]"]
    assert not validate(VerificationCache.open(cache))


def test_wrong_witness_cli(
    test_solver: TestSolver, capsys: pytest.CaptureFixture[str]
) -> None:
    test_solver.configure(WRONG_COUNTEREXAMPLE)
    args = [
        *("-s", str(MULTIPROPERTY_SPEC)),
        *("-v", test_solver.executable),
        *("-n", f"f:{HALF_NETWORK}"),
    ]
    assert main(args) == 0
    out, err = capsys.readouterr()
    assert "p[1]: unknown - the witness found by vnnlibTestSolver was rejected\n" in out
    assert err.startswith(
        "Error: While verifying query 1 of property 'p[1]': The solver said that "
        "the query is satisfiable, but the values that it found are not a witness"
    )


def test_onnx_model(test_solver: TestSolver, tmp_path: Path) -> None:
    """An ONNX model is written to the cache, which can be verified again."""
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    networks = {"f": onnx.load(HALF_NETWORK)}
    events = _compile_and_verify(
        test_solver, MULTIPROPERTY_SPEC, cache, networks=networks
    )
    assert _finished(events) == ["p[0]", "p[1]"]
    assert (cache / ".vcl-networks" / "f.onnx").is_file()
    assert validate(VerificationCache.open(cache))
    # The cache refers to the converted network, so can be verified again.
    events = list(verify(VerificationCache.open(cache), solver=test_solver.executable))
    assert _finished(events) == ["p[0]", "p[1]"]
    # And it can be recompiled to, keeping the converted networks.
    events = _compile_and_verify(
        test_solver, MULTIPROPERTY_SPEC, cache, networks=networks
    )
    assert _finished(events) == ["p[0]", "p[1]"]
    assert validate(VerificationCache.open(cache))


def test_wrong_witness_rejected_with_cache(
    test_solver: TestSolver, tmp_path: Path
) -> None:
    """The witnesses are checked with the ONNX files when verifying a cache."""
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    _compile_and_verify(
        test_solver, MULTIPROPERTY_SPEC, cache, networks={"f": HALF_NETWORK}
    )
    test_solver.configure(WRONG_COUNTEREXAMPLE)
    errors = _query_errors(
        list(verify(VerificationCache.open(cache), solver=test_solver.executable))
    )
    assert isinstance(errors[str(P1)].failure, WitnessRejected)


def test_network_with_several_outputs(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(
        [
            {
                "match": "*",
                "result": "sat",
                "assignments": {"f_X": [0.5], "f_Y_score": [-1.0], "f_Y_other": [0.0]},
            }
        ]
    )
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        "record Output:\n"
        "  score : Real\n"
        "  other : Real\n"
        "\n"
        "network f:\n"
        "  input x:\n"
        "    type = Real\n"
        "  output y:\n"
        "    type = Output\n"
        "\n"
        "property p:\n"
        "  type = Bool\n"
        "  definition = forall x . 0 <= x <= 1 => (f x).score >= 0\n"
    )
    events = _compile_and_verify(
        test_solver, spec, tmp_path / "cache", networks={"f": HALF_NETWORK}
    )
    failure = _query_errors(events)["p"].failure
    assert isinstance(failure, WitnessNotCheckable)
    assert "the network 'f' has several outputs" in str(failure)


def _vector_spec(tmp_path: Path) -> Path:
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        "network f:\n"
        "  input x:\n"
        "    type = Tensor Real [2]\n"
        "  output y:\n"
        "    type = Tensor Real [2]\n"
        "\n"
        "property p:\n"
        "  type = Bool\n"
        "  definition = forall x . 0 <= x ! 0 <= 1 and 0 <= x ! 1 <= 1 => f x ! 1 <= 1\n"
    )
    return spec


def _vector_rules(y: float) -> List[Dict[str, Any]]:
    """Rules under which the solver finds the counterexample `x = [0.5, 1]`."""
    assignments = {"f_X": [0.5, 1.0], "f_Y": [0.0, y]}
    return [{"match": "*", "result": "sat", "assignments": assignments}]


@pytest.mark.parametrize("scale, accepted", [(2.0, True), (0.5, False)])  # type: ignore[untyped-decorator]
def test_onnx_shapes_differ_from_specification(
    test_solver: TestSolver, tmp_path: Path, scale: float, accepted: bool
) -> None:
    """
    An ONNX model whose input and output have an extra dimension of size 1, as
    is common, is applied to the reshaped values, as the solver applies it.
    The counterexample is only a counterexample if `f [0.5, 1] ! 1 > 1`.
    """
    test_solver.configure(_vector_rules(scale))
    network = affine_network(tmp_path / "f.onnx", scale, shape=[1, 2])
    events = _compile_and_verify(
        test_solver, _vector_spec(tmp_path), tmp_path / "cache", networks={"f": network}
    )
    if accepted:
        assert _finished(events) == ["p"]
    else:
        assert isinstance(_query_errors(events)["p"].failure, WitnessRejected)


def test_network_cannot_be_evaluated(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(_vector_rules(2.0))
    network = affine_network(tmp_path / "f.onnx", 2.0, shape=[3])
    events = _compile_and_verify(
        test_solver, _vector_spec(tmp_path), tmp_path / "cache", networks={"f": network}
    )
    failure = _query_errors(events)["p"].failure
    assert isinstance(failure, WitnessNotCheckable)
    assert "evaluating it failed with the error" in str(failure)


################################################################################
# Networks of other libraries


def _multiple_inputs_rules(b: float) -> List[Dict[str, Any]]:
    """
    Rules under which the solver finds `x = { a = [0], b = [0, b] }` as a
    counterexample to `bounded`, i.e. `g x ! 0 > 0.5`, which it is for the
    network `g a b = b[:, 1:] - a` if `b > 0.5`.
    """
    assignments = {"g_X_a": [0.0], "g_X_b": [0.0, b], "g_Y": [b]}
    return [{"match": "*", "result": "sat", "assignments": assignments}]


def _verify_multiple_inputs(
    test_solver: TestSolver,
    backend: Backend[Any],
    network: Any,
    cache: Path,
    b: float,
) -> List[ProgressEvent]:
    test_solver.configure(_multiple_inputs_rules(b))
    return _compile_and_verify(
        test_solver,
        BATCHED_MULTIPLE_INPUTS_NETWORK,
        cache,
        backend=backend,
        networks={"g": network},
    )


def _check_multiple_inputs(
    test_solver: TestSolver, backend: Backend[Any], network: Any, tmp_path: Path
) -> None:
    """
    Checks that a counterexample is accepted, and that a wrong one is rejected,
    for the network `g` with two inputs and a batch dimension. The witnesses
    are checked with the network converted to ONNX.
    """
    cache = tmp_path / "cache"
    events = _verify_multiple_inputs(test_solver, backend, network, cache, 1.0)
    assert _finished(events) == ["bounded"]
    assert (cache / ".vcl-networks" / "g.onnx").is_file()
    events = _verify_multiple_inputs(test_solver, backend, network, cache, 0.25)
    failure = _query_errors(events)["bounded"].failure
    assert isinstance(failure, WitnessRejected)


def _pytorch_network() -> Any:
    import torch

    class G(torch.nn.Module):  # type: ignore[misc]
        def forward(self, a: Any, b: Any) -> Any:
            return b[:, 1:] - a

    return G()


def _pytorch_backend() -> Backend[Any]:
    from vehicle_lang.backend.pytorch import PyTorchBackend

    return PyTorchBackend()


def _tensorflow_backend() -> Backend[Any]:
    from vehicle_lang.backend.tensorflow import TensorFlowBackend

    return TensorFlowBackend()


def _save_pytorch_network(file: Path) -> None:
    import torch

    example = (torch.zeros(1, 1), torch.zeros(1, 2))
    torch.export.save(torch.export.export(_pytorch_network(), example), file)


def _keras_network() -> Any:
    import keras

    a = keras.Input((1,))
    b = keras.Input((2,))
    return keras.Model([a, b], keras.layers.Subtract()([b[:, 1:], a]))


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_pytorch_module(test_solver: TestSolver, tmp_path: Path) -> None:
    _check_multiple_inputs(
        test_solver, _pytorch_backend(), _pytorch_network(), tmp_path
    )


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_pytorch_file(test_solver: TestSolver, tmp_path: Path) -> None:
    file = tmp_path / "g.pt2"
    _save_pytorch_network(file)
    _check_multiple_inputs(test_solver, _pytorch_backend(), file, tmp_path)


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_pytorch_file_cli(
    test_solver: TestSolver, tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    file = tmp_path / "g.pt2"
    _save_pytorch_network(file)
    test_solver.configure(_multiple_inputs_rules(0.25))
    args = [
        *("-s", str(BATCHED_MULTIPLE_INPUTS_NETWORK)),
        *("-v", test_solver.executable),
        *("-n", f"g:{file}"),
        *("-b", "pytorch"),
    ]
    assert main(args) == 0
    out, err = capsys.readouterr()
    assert "the witness found by vnnlibTestSolver was rejected" in out
    # The witness is checked with the network converted to ONNX for the solver.
    assert "evaluated with the ONNX networks given to the solver" in err


@pytest.mark.requires_tensorflow  # type: ignore[untyped-decorator]
def test_keras_model(test_solver: TestSolver, tmp_path: Path) -> None:
    _check_multiple_inputs(
        test_solver, _tensorflow_backend(), _keras_network(), tmp_path
    )


@pytest.mark.requires_tensorflow  # type: ignore[untyped-decorator]
def test_keras_file(test_solver: TestSolver, tmp_path: Path) -> None:
    file = tmp_path / "g.keras"
    _keras_network().save(file)
    _check_multiple_inputs(test_solver, _tensorflow_backend(), file, tmp_path)


################################################################################
# Errors


def _compile(
    specification: Path,
    cache: Path,
    backend: Backend[Any] = ONNX,
    **kwargs: Any,
) -> None:
    compile_queries(
        specification,
        cache,
        backend=backend,
        **kwargs,
    )


def test_unsupported_network_file(tmp_path: Path) -> None:
    network = tmp_path / "network.txt"
    network.write_text("")
    with pytest.raises(UnsupportedNetworkError, match="network.txt"):
        _compile(MULTIPROPERTY_SPEC, tmp_path / "cache", networks={"f": network})


def test_unsupported_network_object(tmp_path: Path) -> None:
    with pytest.raises(UnsupportedNetworkError, match="of type 'dict'"):
        _compile(MULTIPROPERTY_SPEC, tmp_path / "cache", networks={"f": {}})


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_network_of_another_library(tmp_path: Path) -> None:
    networks = {"f": _pytorch_network()}
    with pytest.raises(
        UnsupportedNetworkError, match="is not a network of the ONNX library"
    ):
        _compile(MULTIPROPERTY_SPEC, tmp_path / "cache", networks=networks)


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_network_file_of_another_library(tmp_path: Path) -> None:
    network = tmp_path / "network.keras"
    network.write_text("")
    with pytest.raises(
        UnsupportedNetworkError,
        match="accepts files with the extensions '.onnx', '.pt2'",
    ):
        _compile(
            MULTIPROPERTY_SPEC,
            tmp_path / "cache",
            backend=_pytorch_backend(),
            networks={"f": network},
        )


@pytest.mark.requires_torch  # type: ignore[untyped-decorator]
def test_onnx_file_with_another_backend(tmp_path: Path) -> None:
    # ONNX files are given to the solver as they are, whatever the backend.
    cache = tmp_path / "cache"
    _compile(
        MULTIPROPERTY_SPEC,
        cache,
        backend=_pytorch_backend(),
        networks={"f": HALF_NETWORK},
    )
    assert not (cache / ".vcl-networks").exists()


def test_unknown_backend_cli(capsys: pytest.CaptureFixture[str]) -> None:
    with pytest.raises(SystemExit):
        main(["-s", str(MULTIPROPERTY_SPEC), "-v", "solver", "-b", "jax"])
    assert "invalid choice: 'jax'" in capsys.readouterr().err


def test_unknown_network_shape(tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    spec.write_text(
        "parameter n:\n"
        "  type = Nat\n"
        "\n"
        "network f:\n"
        "  input x:\n"
        "    type = Tensor Real [n]\n"
        "  output y:\n"
        "    type = Tensor Real [1]\n"
        "\n"
        "property p:\n"
        "  type = Bool\n"
        "  definition = forall x . f x ! 0 >= 0\n"
    )
    networks = {"f": onnx.load(HALF_NETWORK)}
    with pytest.raises(UnknownNetworkShapeError, match="'f'"):
        _compile(spec, tmp_path / "cache", networks=networks)


def test_converted_networks_need_a_cache_folder(tmp_path: Path) -> None:
    folder = tmp_path / "folder"
    folder.mkdir()
    (folder / "file.txt").write_text("")
    networks = {"f": onnx.load(HALF_NETWORK)}
    with pytest.raises(OutputFolderNotAVerificationCacheError):
        _compile(MULTIPROPERTY_SPEC, folder, networks=networks)
    # Nothing is written to the folder.
    assert [p.name for p in folder.iterdir()] == ["file.txt"]


def test_affine_network_helper(tmp_path: Path) -> None:
    """The networks used by the tests compute what they say they do."""
    import numpy as np
    from onnx.reference import ReferenceEvaluator

    file = affine_network(tmp_path / "f.onnx", 2.0, 1.0, shape=[2])
    [y] = ReferenceEvaluator(str(file)).run(None, {"x": np.array([1, 2], np.float32)})
    assert y.tolist() == [3.0, 5.0]
    [y] = ReferenceEvaluator(str(HALF_NETWORK)).run(None, {"x": np.float32(0.5)})
    assert float(y) == 0.25
