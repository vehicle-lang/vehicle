def base_version(version: str) -> str:
    from packaging.version import Version

    return Version(version).base_version


def test_main() -> None:
    from vehicle_lang.common import VERSION
    from vehicle_lang.compiler.bindings import session

    exc, out, err, log = session.check_output(["--version"])
    assert isinstance(exc, int) and exc == 0
    assert isinstance(out, str) and base_version(out) == base_version(VERSION)
    assert err is None
    assert log is None


def test_compiler_modules() -> None:
    import importlib

    import vehicle_lang.common as core

    from ..config import PYTHON_TEST_SPECS_PATH

    compile_module = importlib.import_module("vehicle_lang.compiler.compile")
    list_module = importlib.import_module("vehicle_lang.compiler.list")
    typecheck_module = importlib.import_module("vehicle_lang.compiler.typecheck")

    assert core.compile is compile_module.compile
    assert core.list_entities is list_module.list_entities
    assert core.typecheck is typecheck_module.typecheck
    assert (
        typecheck_module.typecheck(PYTHON_TEST_SPECS_PATH / "test_bounded.vcl") is None
    )


def test_compiler_modules_import_first() -> None:
    import subprocess
    import sys

    for module in (
        "vehicle_lang.compiler.bindings.session",
        "vehicle_lang.compiler._haskell.program",
        "vehicle_lang.compiler.compile",
        "vehicle_lang.compiler.list",
        "vehicle_lang.compiler.typecheck",
    ):
        subprocess.run([sys.executable, "-c", f"import {module}"], check=True)


def test_package_namespaces() -> None:
    import importlib
    import pkgutil

    import vehicle_lang

    assert {
        module.name
        for module in pkgutil.iter_modules(vehicle_lang.__path__)
        if not module.name.startswith("_")
    } == {"common", "compiler", "pytorch", "tensorflow", "onnx"}
    for name in ("common", "compiler", "onnx"):
        importlib.import_module(f"vehicle_lang.{name}")


def test_common_exports_do_not_hide_modules() -> None:
    """
    An export with the same name as a submodule replaces it as an attribute of
    the package, so `import vehicle_lang.common.x as x` would give the export.
    """
    import pkgutil

    import vehicle_lang.common as core

    modules = {module.name for module in pkgutil.iter_modules(core.__path__)}
    assert modules.isdisjoint(core.__all__)


def test_common_does_not_import_optional_frameworks() -> None:
    import subprocess
    import sys

    subprocess.run(
        [
            sys.executable,
            "-c",
            (
                "import sys; import vehicle_lang.common; "
                "assert 'torch' not in sys.modules; "
                "assert 'tensorflow' not in sys.modules"
            ),
        ],
        check=True,
    )
