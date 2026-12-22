import pytest


def base_version(version: str) -> str:
    from packaging.version import Version

    return Version(version).base_version


def test_main() -> None:
    from vehicle_lang import __version__
    from vehicle_lang.common.compiler.bindings import session

    exc, out, err, log = session.check_output(["--version"])
    assert isinstance(exc, int) and exc == 0
    assert isinstance(out, str) and base_version(out) == base_version(__version__)
    assert err is None
    assert log is None


def test_compiler_modules() -> None:
    from vehicle_lang.common.compiler.typecheck import typecheck

    from ..helpers.paths import DATA_PATH

    assert typecheck(DATA_PATH / "test_bounded.vcl") is None


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_compiler_modules_import_first() -> None:
    import subprocess
    import sys

    for module in (
        "vehicle_lang.common.compiler.bindings.session",
        "vehicle_lang.common.compiler._haskell.program",
        "vehicle_lang.common.compiler.compile",
        "vehicle_lang.common.compiler.list",
        "vehicle_lang.common.compiler.typecheck",
    ):
        subprocess.run([sys.executable, "-c", f"import {module}"], check=True)


# The public modules of `vehicle_lang` that export the functionality of Vehicle.
FUNCTIONALITY_MODULES = (
    "verification",
    "validation",
    "training",
    "searching",
    "exporting",
)


def test_package_namespaces() -> None:
    import importlib
    import pkgutil

    import vehicle_lang

    public_modules = {
        "common",
        "backend",
        *FUNCTIONALITY_MODULES,
    }
    assert {
        module.name
        for module in pkgutil.iter_modules(vehicle_lang.__path__)
        if not module.name.startswith("_")
    } == public_modules
    for name in (*public_modules, "backend.onnx", "backend.onnx.reference"):
        importlib.import_module(f"vehicle_lang.{name}")

    import vehicle_lang.backend

    assert {
        module.name for module in pkgutil.iter_modules(vehicle_lang.backend.__path__)
    } == {"abstract", "pytorch", "tensorflow", "onnx"}


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "name",
    (
        "vehicle_lang",
        "vehicle_lang.common",
        *(f"vehicle_lang.{module}" for module in FUNCTIONALITY_MODULES),
    ),
)
def test_exports_do_not_hide_modules(name: str) -> None:
    """
    An export with the same name as a submodule replaces it as an attribute of
    the package, so `import vehicle_lang.x.y as y` would give the export.
    """
    import importlib
    import pkgutil

    package = importlib.import_module(name)
    modules = {module.name for module in pkgutil.iter_modules(package.__path__)}
    assert modules.isdisjoint(package.__all__)


@pytest.mark.slow  # type: ignore[untyped-decorator]
@pytest.mark.parametrize("name", FUNCTIONALITY_MODULES)  # type: ignore[untyped-decorator]
def test_functionality_modules_import_first(name: str) -> None:
    """Each functionality can be imported before anything else in `vehicle_lang`."""
    import subprocess
    import sys

    subprocess.run([sys.executable, "-c", f"import vehicle_lang.{name}"], check=True)


@pytest.mark.slow  # type: ignore[untyped-decorator]
@pytest.mark.parametrize("name", ("common", *FUNCTIONALITY_MODULES))  # type: ignore[untyped-decorator]
def test_does_not_import_optional_frameworks(name: str) -> None:
    import subprocess
    import sys

    subprocess.run(
        [
            sys.executable,
            "-c",
            (
                f"import sys; import vehicle_lang.{name}; "
                "assert 'torch' not in sys.modules; "
                "assert 'tensorflow' not in sys.modules"
            ),
        ],
        check=True,
    )
