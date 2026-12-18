import os
import sys
from importlib import import_module
from pathlib import Path
from types import ModuleType
from typing import List

__all__: List[str] = [
    "VEHICLE_PATH",
    "require_optional_dependency",
]


# Needs to be kept up to date with `Vehicle.Prelude.IO.getVehiclePath`
VEHICLE_PATH = Path(
    os.environ.get(
        "VEHICLE_PATH",
        Path(
            os.environ.get(
                "APPDATA" if sys.platform == "win32" else "HOME", Path.home()
            )
        )
        / ".vehicle",
    )
)


SUPPORTED_PLATFORMS_URL = (
    "https://vehicle-lang.readthedocs.io/en/latest/installation.html"
    "#supported-platforms"
)


def require_optional_dependency(
    package_name: str,
    *,
    extra: str,
    feature: str,
) -> ModuleType:
    """Import an optional dependency or raise a helpful error."""
    try:
        return import_module(package_name)
    except ModuleNotFoundError as exc:  # pragma: no cover - clarity outweighs
        message = (
            f"{feature} requires the optional dependency '{package_name}'. "
            f'Install it with `pip install "vehicle-lang[{extra}]"`. '
            "If that fails, it may not be available for your platform and version of "
            f"Python, see {SUPPORTED_PLATFORMS_URL}."
        )
        raise ModuleNotFoundError(message) from exc
