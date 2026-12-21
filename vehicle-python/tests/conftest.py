"""
Fixtures shared by the tests in more than one folder, which pytest makes
available to every test without them being imported, and the skipping of the
tests whose dependencies are not installed.
"""

from importlib.util import find_spec

import pytest

from .helpers.frameworks import FRAMEWORKS, Framework

# The modules needed by the tests with each mark, which are registered in
# `pyproject.toml`.
REQUIRED_MODULES = {
    "requires_torch": "torch",
    "requires_tensorflow": "tensorflow",
}


def pytest_runtest_setup(item: pytest.Item) -> None:
    for mark, module in REQUIRED_MODULES.items():
        if item.get_closest_marker(mark) and find_spec(module) is None:
            pytest.skip(f"{module} is not installed")


@pytest.fixture(  # type: ignore[untyped-decorator]
    params=[pytest.param(name, marks=mark) for name, (_, mark) in FRAMEWORKS.items()]
)
def framework(request: pytest.FixtureRequest) -> Framework:
    """Each machine learning framework in turn, if it is installed."""
    framework, _ = FRAMEWORKS[request.param]
    return framework()
