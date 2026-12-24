"""
Tests for reading the verification cache produced by `vehicle compile queries`
and for checking the integrity of the resources it was compiled from.
"""

import json
import os
from fractions import Fraction
from pathlib import Path
from typing import List, Set

import pytest
from vehicle_lang.common._cache import (
    Cache,
    CacheBackend,
    SearchCache,
    VerificationCache,
    VerificationCacheError,
    read_property_plan_file,
)
from vehicle_lang.common._integrity import (
    AlteredResourcesError,
    MissingResourcesError,
    check_resources_integrity,
    hash_file,
)
from vehicle_lang.common.compiler._haskell.data import (
    BooleanExpr,
    ConstantTensor,
    DenseTensor,
    NonTrivial,
    Query,
    QuerySet,
    Trivial,
    boolean_expr_children,
    tensor_values,
)
from vehicle_lang.common.compiler._haskell.program import DefFunction, Main
from vehicle_lang.common.compiler._haskell.resource import (
    PlainTensor,
    RecordTensor,
    UniModal,
)
from vehicle_lang.common.compiler._haskell.verification import (
    MultiProperty,
    PropertyAddress,
    QueryAddress,
    QuerySetPlan,
    ReconstructTensorVariable,
    ResourcesIntegrityInfo,
    SingleProperty,
    SolveEquality,
    SolveInequalities,
    multi_property_leaves,
    property_plan_size,
    query_plans,
)

from ..helpers.compile import (
    MULTIPROPERTY_SPEC,
    CompiledSpecification,
    compile_specification,
)
from ..helpers.paths import HASKELL_GOLDEN_TESTS_PATH
from ..helpers.verification import P0, P1

#############
## Helpers ##
#############


def _golden_plan_files() -> List[Path]:
    """
    The golden verification plans that are checked by the Haskell golden tests,
    i.e. those produced by a test. Other golden plans may be out of date.
    """
    files: Set[Path] = set()
    for test_file in HASKELL_GOLDEN_TESTS_PATH.glob("**/test.json"):
        tests = json.loads(test_file.read_text())
        for test in tests if isinstance(tests, list) else [tests]:
            for pattern in test.get("produces", []):
                if pattern.endswith(".vcl-plan"):
                    files.update(test_file.parent.glob(pattern + ".golden"))
    return sorted(files)


def _compile(tmp_path: Path) -> CompiledSpecification:
    return compile_specification(tmp_path, MULTIPROPERTY_SPEC.read_text())


def _query_sets(expr: BooleanExpr[QuerySet[QuerySetPlan]]) -> List[QuerySetPlan]:
    if isinstance(expr, Query):
        return [expr.value.querySet]
    return [q for child in boolean_expr_children(expr) for q in _query_sets(child)]


GOLDEN_PLAN_FILES = _golden_plan_files()

###########
## Tests ##
###########


def test_golden_plans_found() -> None:
    # Guards against the test below silently checking nothing.
    assert len(GOLDEN_PLAN_FILES) > 50


@pytest.mark.parametrize(
    "plan_file",
    GOLDEN_PLAN_FILES,
    ids=[str(p.relative_to(HASKELL_GOLDEN_TESTS_PATH)) for p in GOLDEN_PLAN_FILES],
)  # type: ignore[untyped-decorator]
def test_decode_golden_plan(plan_file: Path) -> None:
    plan = read_property_plan_file(plan_file)
    if isinstance(plan, Trivial):
        assert property_plan_size(plan) == 0
        return

    assert isinstance(plan, NonTrivial)
    queries = query_plans(plan.value)
    assert property_plan_size(plan) == len(queries)

    # Every query belongs to the same property and they are numbered from 1.
    assert len({str(q.queryAddress.property) for q in queries}) == 1
    assert [q.queryAddress.queryID for q in queries] == list(range(1, len(queries) + 1))

    # Every query refers only to variables within its query set.
    def check(expr: BooleanExpr[QuerySet[QuerySetPlan]]) -> None:
        if not isinstance(expr, Query):
            children = boolean_expr_children(expr)
            assert children
            for child in children:
                check(child)
            return
        query_set: QuerySetPlan = expr.value.querySet
        variables = query_set.querySetVariables
        context_size = len(variables.vehicleVariableCtx)
        assert all(0 <= v < context_size for v, _ in variables.userVariables)
        assert query_set.partitions.unDisjunctAll
        for partition in query_set.partitions.unDisjunctAll:
            assert partition.partitionQueries.unDisjunctAll
            for query in partition.partitionQueries.unDisjunctAll:
                assert query.metaNetwork
                assert all(
                    0 <= v < context_size for v in query.queryVariableMapping.values()
                )
                for step in (*query.querySteps, *partition.partitionSteps):
                    if isinstance(step, SolveEquality):
                        variable = step.variable.nestedStartingVariable
                        assert 0 <= variable < context_size
                    elif isinstance(step, SolveInequalities):
                        assert 0 <= step.variable < context_size

    check(plan.value)


def test_decode_golden_plan_details() -> None:
    """Checks the decoded values of an example plan in detail."""
    plan = read_property_plan_file(
        HASKELL_GOLDEN_TESTS_PATH
        / "specifications/andGate/VNNLib.queries/andGateCorrect/plan.vcl-plan.golden"
    )
    assert isinstance(plan, NonTrivial)
    assert isinstance(plan.value, Query)
    assert plan.value.value.negated
    query_set: QuerySetPlan = plan.value.value.querySet

    # The user variables `x1` and `x2` are the outermost variables.
    variables = query_set.querySetVariables
    assert {variables.variable_name(v) for v, _ in variables.userVariables} == {
        "x1",
        "x2",
    }

    partition = query_set.partitions.unDisjunctAll[0]
    first_step = partition.partitionSteps[0]
    assert isinstance(first_step, SolveEquality)
    assert first_step.variable.nestedTensorRep == PlainTensor((), ())
    assert first_step.expression.coefficients == ((3, Fraction(1)),)
    assert first_step.expression.constantValue == ConstantTensor((), Fraction(0))

    query = partition.partitionQueries.unDisjunctAll[0]
    address = QueryAddress(1, PropertyAddress("andGateCorrect", ()))
    assert query.queryAddress == address
    assert query.queryVariableMapping == {
        "andGate_X[0]": 3,
        "andGate_X[1]": 4,
        "andGate_Y[0]": 6,
    }
    assert variables.variable_name(3) == "andGate₀[input]!0"
    [(name, info, applications)] = query.metaNetwork
    assert name == "andGate"
    assert applications == 1
    assert info.networkFilepath == "fake.onnx"
    assert info.networkType.networkInputType == UniModal(PlainTensor((), (2,)))
    assert info.networkType.networkOutputType == UniModal(PlainTensor((), (1,)))


def test_decode_golden_record_plan() -> None:
    plan = read_property_plan_file(
        HASKELL_GOLDEN_TESTS_PATH
        / "features/tensorLike-quantifier/VNNLib.queries/p/plan.vcl-plan.golden"
    )
    assert isinstance(plan, NonTrivial)
    representations = [
        step.variable.nestedTensorRep
        for query in query_plans(plan.value)
        for step in query.querySteps
        if isinstance(step, ReconstructTensorVariable)
    ]
    assert representations
    record = representations[0]
    assert isinstance(record, RecordTensor)
    assert record.identifier.identifierName == "Pair"
    assert [name for name, _ in record.fields] == ["a", "b"]
    assert record.shape == (2,)

    # The user variable `x` is recorded as a record, so that its value can be
    # reconstructed as one.
    assert isinstance(plan.value, Query)
    query_set: QuerySetPlan = plan.value.value.querySet
    variables = query_set.querySetVariables
    [(variable, user_variable)] = variables.userVariables
    assert variables.variable_name(variable) == "x"
    assert user_variable.userVariableRep == record
    assert user_variable.userVariableType == "Pair"


def test_decode_golden_cache_index() -> None:
    golden = HASKELL_GOLDEN_TESTS_PATH / "specifications/andGate/VNNLib.queries"
    index = VerificationCache.open(golden).read_index()
    resources = index.resourcesIntegrityInfo
    assert resources.specificationSummary.filePath == "spec.vcl"
    assert [r.name for r in resources.networkSummaries] == ["andGate"]
    assert resources.datasetSummaries == ()
    assert resources.parameterSummaries == {}
    assert index.properties == (
        ("andGateCorrect", SingleProperty(PropertyAddress("andGateCorrect", ()))),
    )


def test_dense_tensor_values() -> None:
    assert tensor_values(ConstantTensor((2, 2), Fraction(3))) == (Fraction(3),) * 4
    values = (Fraction(1), Fraction(1, 2))
    assert tensor_values(DenseTensor((2,), values)) == values


def test_file_names(tmp_path: Path) -> None:
    cache = Cache(tmp_path)
    assert cache.index_path(CacheBackend.VERIFICATION) == (
        cache.folder / ".vcl-cache-index"
    )
    assert cache.index_path(CacheBackend.SEARCH) == cache.folder / ".vcl-search-index"
    # The handles can only be opened once the cache has been compiled.
    assert cache.verification() is None and cache.search() is None
    for backend in CacheBackend:
        cache.index_path(backend).touch()
    verification, search = VerificationCache(cache), SearchCache(cache)
    address = PropertyAddress("p", (1, 0))
    assert str(address) == "p[0,1]"
    folder = cache.folder / "p-0-1"
    assert cache.property_folder(address) == folder
    assert cache.networks_folder == cache.folder / ".vcl-networks"
    assert verification.index_path == cache.folder / ".vcl-cache-index"
    assert verification.plan_path(address) == folder / "plan.vcl-plan"
    assert verification.result_path(address) == folder / "verification.vcl-result"
    assert verification.query_path(QueryAddress(3, address)) == folder / "query3.txt"
    assert verification.witness_predicates_path == (
        cache.folder / ".vcl-witness-predicates"
    )
    assert search.index_path == cache.folder / ".vcl-search-index"
    assert search.result_path(address) == folder / "search.vcl-result"
    assert search.tree_path(address) == folder / "search.vcl-search"
    assert search.program_path == cache.folder / ".vcl-search-program"


def test_read_compiled_cache(tmp_path: Path) -> None:
    """
    Reads a cache freshly compiled by Vehicle, which checks that the Python
    decoder agrees with the current Haskell encoder, and the file names with
    those used by Vehicle.
    """
    compiled = _compile(tmp_path)
    spec, onnx = compiled.specification, compiled.network
    verification = VerificationCache.open(compiled.cache)
    index = verification.read_index()

    resources = index.resourcesIntegrityInfo
    assert resources.specificationSummary.filePath == str(spec)
    assert [n.name for n in resources.networkSummaries] == ["f"]
    assert resources.networkSummaries[0].filePath == str(onnx)

    [(name, tree)] = index.properties
    assert name == "p"
    assert isinstance(tree, MultiProperty)
    assert all(isinstance(child, SingleProperty) for child in tree.properties)
    addresses = multi_property_leaves(tree)
    assert addresses == [P0, P1]

    witness_predicates = verification.read_witness_predicates()
    assert isinstance(witness_predicates, Main)
    functions = {
        d.name for d in witness_predicates.declarations if isinstance(d, DefFunction)
    }

    for address in addresses:
        plan = verification.read_plan(address)
        assert isinstance(plan, NonTrivial)
        for query in query_plans(plan.value):
            assert query.queryAddress.property == address
            assert verification.query_path(query.queryAddress).is_file()
        # The witness predicate of every query set is in the witness predicates.
        for query_set in _query_sets(plan.value):
            assert query_set.witnessPredicate in functions


def _resources(cache: Path) -> ResourcesIntegrityInfo:
    return VerificationCache.open(cache).read_index().resourcesIntegrityInfo


def test_hashes_match_vehicle(tmp_path: Path) -> None:
    compiled = _compile(tmp_path)
    spec, onnx = compiled.specification, compiled.network
    resources = _resources(compiled.cache)
    assert resources.specificationSummary.fileHash == hash_file(spec)
    assert resources.networkSummaries[0].fileHash == hash_file(onnx)
    check_resources_integrity(resources)


def test_altered_resource(tmp_path: Path) -> None:
    compiled = _compile(tmp_path)
    onnx, cache = compiled.network, compiled.cache
    with open(onnx, "ab") as file:
        file.write(b"altered")
    with pytest.raises(AlteredResourcesError) as info:
        check_resources_integrity(_resources(cache))
    assert [r.name for r in info.value.resources] == ["f"]
    assert "have been altered" in str(info.value)


def test_missing_resources_take_precedence(tmp_path: Path) -> None:
    compiled = _compile(tmp_path)
    spec, onnx, cache = compiled.specification, compiled.network, compiled.cache
    with open(spec, "a") as file:
        file.write("\n")
    os.remove(onnx)
    with pytest.raises(MissingResourcesError) as info:
        check_resources_integrity(_resources(cache))
    [resource] = info.value.resources
    assert (resource.name, Path(resource.filePath)) == ("f", onnx)
    assert "cannot be found" in str(info.value)


def test_missing_cache_index(tmp_path: Path) -> None:
    with pytest.raises(
        VerificationCacheError, match="vcl-cache-index.*compile_queries"
    ):
        VerificationCache.open(tmp_path)
    with pytest.raises(
        VerificationCacheError, match="vcl-search-index.*compile_search"
    ):
        SearchCache.open(tmp_path)


def test_invalid_json(tmp_path: Path) -> None:
    plan_file = tmp_path / "p.vcl-plan"
    plan_file.write_text("{")
    with pytest.raises(VerificationCacheError, match="invalid JSON"):
        read_property_plan_file(plan_file)


def test_malformed_plan_reports_location(tmp_path: Path) -> None:
    plan_file = tmp_path / "p.vcl-plan"
    plan_file.write_text(
        json.dumps(
            {
                "tag": "PropertyVerificationPlan",
                "propertyPlan": {
                    "tag": "NonTrivial",
                    "contents": {"tag": "Oops", "contents": []},
                },
            }
        )
    )
    with pytest.raises(
        VerificationCacheError,
        match=r"could not find class Oops.*PropertyVerificationPlan\.propertyPlan",
    ):
        read_property_plan_file(plan_file)
