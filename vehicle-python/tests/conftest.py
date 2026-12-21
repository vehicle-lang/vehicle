"""
Fixtures shared by the tests in more than one folder, which pytest makes
available to every test without them being imported.
"""

import pytest

from .helpers.frameworks import FRAMEWORKS, Framework, load_framework


@pytest.fixture(params=list(FRAMEWORKS))  # type: ignore[untyped-decorator]
def framework(request: pytest.FixtureRequest) -> Framework:
    """Each machine learning framework in turn, if it is installed."""
    return load_framework(request.param)
