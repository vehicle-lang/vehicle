"""The folders that the tests read specifications and other resources from."""

from pathlib import Path

# The resources used by the Python tests.
DATA_PATH = Path(__file__).parent.parent / "data"

# The golden tests of the Haskell compiler. Only tests that check the Python
# bindings against the golden files, e.g. that each golden plan can be
# decoded, should read from here: tests that just need a specification should
# use one in `DATA_PATH`.
HASKELL_GOLDEN_TESTS_PATH = (
    Path(__file__).parent.parent.parent.parent / "vehicle-compiler" / "tests" / "golden"
)
