from pathlib import Path
from typing import Dict

import pytest
from vehicle_lang.common._cache import VerificationCache
from vehicle_lang.common.compiler._haskell.verification import multi_property_leaves
from vehicle_lang.common.compiler.list import (
    DatasetFilePerField,
    DatasetIndexType,
    DatasetListType,
    DatasetRealType,
    DatasetRecordType,
    DatasetTensorType,
    DatasetVectorType,
    Identifier,
    Inferred,
    Invalid,
    KnownDims,
    KnownSize,
    LogicSummary,
    MultiModal,
    NetworkType,
    NotProvided,
    OpaqueDims,
    OpaqueSize,
    ParameterIndexType,
    ParameterNatType,
    PlainTensor,
    Provided,
    RecordTensor,
    ResourceStatus,
    SizeSummary,
    TensorOfRecords,
    UniModal,
    UnknownResourceSummary,
    list_entities,
)
from vehicle_lang.common.progress import (
    PropertyAddress,
)

from ..helpers.compile import FAKE_NETWORK, compile_queries
from ..helpers.paths import DATA_PATH, HASKELL_GOLDEN_TESTS_PATH

GOLDEN_SPEC_FILES = sorted(
    (HASKELL_GOLDEN_TESTS_PATH / "specifications").glob("*/*.vcl")
)


@pytest.mark.parametrize("spec_path", GOLDEN_SPEC_FILES)  # type: ignore[untyped-decorator]
def test_golden_spec_list_decode(spec_path: Path) -> None:
    """
    Tests that the Python bindings for listing entities in a Vehicle specification works.
    """
    list_entities(spec_path)


def test_property_addresses_match_verification(tmp_path: Path) -> None:
    """
    Tests that the addresses of the properties listed are those used in
    verification, for a property with more than one dimension.
    """
    spec = DATA_PATH / "test_trivial.vcl"
    [summary] = [p for p in list_entities(spec).properties if p.name == "multiProperty"]
    assert summary.dimensions == [3, 1]

    cache = tmp_path / "cache"
    compile_queries(spec, cache, {"f": FAKE_NETWORK})
    [tree] = [
        tree
        for name, tree in VerificationCache.open(cache).read_index().properties
        if name == "multiProperty"
    ]
    assert summary.addresses() == multi_property_leaves(tree)
    # The element `[1][0]` has its indices stored innermost first.
    assert summary.addresses()[1] == PropertyAddress("multiProperty", (0, 1))


def test_resource_types() -> None:
    """
    Tests that the structured types of the resources are decoded, including
    sizes that depend on parameters whose values are not provided.
    """
    spec = DATA_PATH / "test_resource_types.vcl"
    summary = list_entities(spec)
    networks = {n.name: n.networkType for n in summary.networks}
    datasets = {d.name: d.datasetType for d in summary.datasets}
    parameters = {p.name: p.parameterType for p in summary.parameters}

    # A multi-modal network whose dimensions depend on parameters.
    f = networks["f"]
    assert isinstance(f, NetworkType)
    assert f.networkOutputType == UniModal(
        PlainTensor((), KnownDims((OpaqueSize("numClasses", ("numClasses",)),)))
    )
    f_input = f.networkInputType
    assert isinstance(f_input, MultiModal)
    assert [name for name, _ in f_input.representations] == ["image", "meta"]
    [(_, image), (_, meta)] = f_input.representations
    assert image == PlainTensor(
        (), KnownDims((OpaqueSize("inputSize", ("inputSize",)),))
    )
    assert isinstance(meta, RecordTensor)
    assert meta.shape == (2,)

    # A network whose input and output are tensor records.
    g = networks["g"]
    assert isinstance(g.networkInputType, UniModal)
    assert isinstance(g.networkInputType.representation, RecordTensor)
    assert g.networkInputType.representation.shape == (2,)

    # A network whose number of input dimensions depends on a parameter.
    h_input = networks["h"].networkInputType
    assert isinstance(h_input, UniModal)
    assert isinstance(h_input.representation, PlainTensor)
    assert isinstance(h_input.representation.dimensions, OpaqueDims)
    assert h_input.representation.dimensions.parameters == ("flag",)
    with pytest.raises(ValueError):
        h_input.representation.shape

    # Datasets.
    pairs = datasets["pairs"]
    assert isinstance(pairs, DatasetVectorType)
    assert pairs.size == OpaqueSize("n", ("n",))
    assert isinstance(pairs.elementType, DatasetRecordType)
    assert [name for name, _ in pairs.elementType.fields] == ["a", "b"]

    images = datasets["images"]
    assert isinstance(images, DatasetTensorType)
    assert images.dimensions == KnownDims(
        (OpaqueSize("n", ("n",)), OpaqueSize("inputSize", ("inputSize",)))
    )

    # An index is a tensor of indices of rank zero.
    assert datasets["labels"] == DatasetListType(
        DatasetTensorType(
            DatasetIndexType(OpaqueSize("numClasses", ("numClasses",))), KnownDims(())
        )
    )

    shifted = datasets["shifted"]
    assert isinstance(shifted, DatasetVectorType)
    assert shifted.size == OpaqueSize("inputSize + 1", ("inputSize",))

    # Parameters.
    assert parameters["inputSize"] == ParameterNatType()
    assert parameters["label"] == ParameterIndexType(
        OpaqueSize("numClasses", ("numClasses",))
    )


def test_dataset_file_per_field() -> None:
    """
    Tests that the type of a dataset of records is decoded, and that the files
    for its fields can be provided.
    """
    spec = DATA_PATH / "test_dataset_records.vcl"
    [dataset] = list_entities(spec).datasets
    size = OpaqueSize("n", ("n",))
    point = DatasetTensorType(DatasetRealType(), KnownDims((KnownSize(2),)))
    label = DatasetTensorType(DatasetIndexType(KnownSize(4)), KnownDims(()))
    assert dataset.datasetType == DatasetVectorType(
        DatasetFilePerField(
            Identifier("User", "Example"), (("point", point), ("label", label))
        ),
        size,
    )

    # The points have the wrong number of dimensions, but the labels are valid.
    summary = list_entities(
        spec,
        datasets={
            "examples.point": DATA_PATH / "dataset-nat-4.idx",
            "examples.label": DATA_PATH / "dataset-nat-4.idx",
        },
    )
    assert not summary.unknownResources
    [dataset] = summary.datasets
    assert isinstance(dataset.status, Invalid)
    [error] = dataset.status.problems
    assert "Mismatch in the dimensions of dataset 'examples'" in error.problem


def test_resource_types_known_sizes() -> None:
    """Tests that the sizes are known once the parameters are provided."""
    spec = DATA_PATH / "test_resource_types.vcl"
    summary = list_entities(spec, parameters={"inputSize": 3, "numClasses": 2})
    [f] = [n.networkType for n in summary.networks if n.name == "f"]
    assert f.networkOutputType == UniModal(PlainTensor((), KnownDims((KnownSize(2),))))
    assert isinstance(f.networkOutputType, UniModal)
    assert f.networkOutputType.representation.shape == (2,)
    # Provided parameters no longer appear among the dependencies of a size.
    [shifted] = [d.datasetType for d in summary.datasets if d.name == "shifted"]
    assert isinstance(shifted, DatasetVectorType)
    assert shifted.size == OpaqueSize("3 + 1", ())
    size: SizeSummary = KnownSize(3)
    assert size.value == 3
    with pytest.raises(ValueError):
        OpaqueSize("n", ("n",)).value


def test_list_type_representations() -> None:
    """
    Tests that the tensor representations of tensor-like type synonyms are
    listed.
    """
    summary = list_entities(
        DATA_PATH / "test_type_representations.vcl",
        datasets={"d": DATA_PATH / "dataset-nat-4.idx"},
    )
    reps = {t.name: t.tensorRepresentation for t in summary.types}
    scalar = PlainTensor((), KnownDims(()))
    record = RecordTensor(
        Identifier("User", "Measurements"),
        (("temperature", scalar), ("pressure", scalar)),
    )
    assert reps["Plain"] == PlainTensor((), KnownDims((KnownSize(2), KnownSize(3))))
    assert reps["Single"] == record
    assert reps["Many"] == TensorOfRecords(KnownDims((KnownSize(5),)), record)
    assert reps["Sized"] == PlainTensor((), KnownDims((KnownSize(4),)))
    assert reps["NotTensor"] is None
    assert reps["Function"] is None
    assert reps["Image"] is None
    assert reps["Colour"] is None


def test_list_resource_statuses() -> None:
    """
    Tests that invalid or unknown resources are reported in the summary rather
    than raising an error.
    """
    dataset = DATA_PATH / "dataset-nat-4.idx"
    summary = list_entities(
        DATA_PATH / "test_resource_status.vcl",
        networks={"f": FAKE_NETWORK},
        datasets={"d": dataset, "e": dataset},
        parameters={
            "epsilon": "1.5abc",
            "k": 3,
            "label": 2,
            "badLabel": 7,
            "otherLabel": 3,
            "typo": 1,
        },
    )
    statuses: Dict[str, ResourceStatus] = {
        **{r.name: r.status for r in summary.networks},
        **{r.name: r.status for r in summary.datasets},
        **{r.name: r.status for r in summary.parameters},
    }
    assert statuses["n"] == Inferred(4)
    assert isinstance(statuses["m"], NotProvided)
    assert isinstance(statuses["f"], Provided)
    assert isinstance(statuses["d"], Provided)
    assert isinstance(statuses["e"], Invalid)
    assert isinstance(statuses["epsilon"], Invalid)
    assert isinstance(statuses["flag"], NotProvided)
    assert isinstance(statuses["k"], Provided)
    # The sizes of these are inferred from a dataset declared after them.
    assert isinstance(statuses["label"], Provided)
    assert isinstance(statuses["badLabel"], Invalid)
    assert isinstance(statuses["otherLabel"], Provided)
    assert "1.5abc" in statuses["epsilon"].errors[0].problem
    assert statuses["k"].errors == ()
    assert summary.unknownResources == [UnknownResourceSummary("Parameter", "typo")]


def test_list_logics() -> None:
    """
    Tests that both the builtin differentiable logics and those declared in
    the specification are listed.
    """
    summary = list_entities(DATA_PATH / "test_custom_logic.vcl")
    assert [(logic.name, logic.builtin) for logic in summary.logics] == [
        ("VehicleLoss", True),
        ("DL2Loss", True),
        ("QLLAdditive", True),
        ("CustomLoss", False),
    ]
    assert all(isinstance(logic, LogicSummary) for logic in summary.logics)
    assert all((logic.provenance is None) == logic.builtin for logic in summary.logics)


def test_list_dependencies() -> None:
    """
    Tests that the resources that properties depend on, and the parameters that
    logics depend on, directly or indirectly, are listed in the order in which
    they are declared.
    """
    summary = list_entities(DATA_PATH / "test_mnist_robustness.vcl")
    [robust] = summary.properties
    assert robust.dependencies == [
        "classifier",
        "epsilon",
        # Only referred to in the types of the datasets.
        "n",
        "trainingImages",
        "trainingLabels",
    ]

    summary = list_entities(DATA_PATH / "test_logic_parameterised.vcl")
    logic_parameters = {
        logic.name: [
            (parameter.name, parameter.builtin) for parameter in logic.parameters
        ]
        for logic in summary.logics
    }
    assert logic_parameters == {
        "VehicleLoss": [],
        "DL2Loss": [],
        "QLLAdditive": [("qllTemperature", True)],
        "CustomLogic": [("p", False)],
    }

    # Only the parameters declared in the specification are listed as its
    # parameters, rather than those of the builtin logics.
    assert [parameter.name for parameter in summary.parameters] == ["p"]
