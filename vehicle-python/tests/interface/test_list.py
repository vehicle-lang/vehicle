from pathlib import Path

import pytest
import vehicle_lang as vcl
from vehicle_lang import session
from vehicle_lang.verify import PropertyAddress
from vehicle_lang.verify._plan import multi_property_addresses, read_cache_index

from ..config import HASKELL_GOLDEN_TESTS_PATH

GOLDEN_SPEC_FILES = (HASKELL_GOLDEN_TESTS_PATH / "specifications").glob("*/*.vcl")


@pytest.mark.parametrize("spec_path", GOLDEN_SPEC_FILES)  # type: ignore[untyped-decorator]
def test_golden_spec_list_decode(spec_path: Path) -> None:
    """
    Tests that the Python bindings for listing entities in a Vehicle specification works.
    """
    vcl.list_entities(spec_path)


def test_property_addresses_match_verification(tmp_path: Path) -> None:
    """
    Tests that the addresses of the properties listed are those used in
    verification, for a property with more than one dimension.
    """
    spec = HASKELL_GOLDEN_TESTS_PATH / "warnings/trivial/spec.vcl"
    [summary] = [
        p for p in vcl.list_entities(spec).properties if p.name == "multiProperty"
    ]
    assert summary.dimensions == [3, 1]

    cache = tmp_path / "cache"
    session.execute_command(
        [
            "compile",
            "queries",
            "--format",
            "VNNLibQueries",
            "--specification",
            str(spec),
            "--declaration",
            "multiProperty",
            "--network",
            f"f:{spec.parent / 'fake.onnx'}",
            "--output",
            str(cache),
        ]
    )
    [(_, tree)] = read_cache_index(cache).properties
    assert summary.addresses() == multi_property_addresses(tree)
    # The element `[1][0]` has its indices stored innermost first.
    assert summary.addresses()[1] == PropertyAddress("multiProperty", (0, 1))
