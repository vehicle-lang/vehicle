"""Exporting specifications to interactive theorem provers."""

from pathlib import Path
from typing import Any, List, Mapping, Optional

from ..common._cache import VerificationCache
from ..common.compiler.bindings import session
from ..common.compiler.typing import ITP as ITP
from ..common.compiler.typing import DeclarationName


def export(
    target: ITP,
    cache: VerificationCache,
    *,
    output_file: Optional[str | Path] = None,
    module_name: Optional[str] = None,
) -> Optional[str]:
    """
    Export a specification that has been verified to an interactive theorem
    prover (ITP), using the results in its verification cache. Its properties
    are exported as proven facts.

    The specification, networks, datasets and parameters are all read from the
    cache.

    :param target: The ITP to export to.
    :param cache: The verification cache.
    :param output_file: The location to write the exported code to. If not provided then the code is returned instead.
    :param module_name: Override the name of the exported module.

    :returns: The exported code, or `None` if it was written to `output_file`.

    :raises VehicleUserError: If the specification cannot be exported to the ITP.
    :raises VehicleInternalError: If the verification cache cannot be read.
    """
    return _export(target, ["--cache", str(cache.folder)], output_file, module_name)


def export_as_assumptions(
    target: ITP,
    specification: str | Path,
    *,
    networks: Optional[Mapping[DeclarationName, str | Path]] = None,
    datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
    parameters: Optional[Mapping[DeclarationName, Any]] = None,
    output_file: Optional[str | Path] = None,
    module_name: Optional[str] = None,
) -> Optional[str]:
    """
    Export a specification that has not been verified to an interactive
    theorem prover (ITP). Its properties are exported as assumptions, e.g.
    postulates in Agda and axioms in Rocq, rather than as proven facts.

    :param target: The ITP to export to.
    :param specification: The location of the specification.
    :param networks: A map from the network names in the specification to files containing the networks.
    :param datasets: A map from the dataset names in the specification to files containing the datasets.
    :param parameters: A map from the parameter names in the specification to their values.
    :param output_file: The location to write the exported code to. If not provided then the code is returned instead.
    :param module_name: Override the name of the exported module.

    :returns: The exported code, or `None` if it was written to `output_file`.

    :raises VehicleUserError: If the specification cannot be exported to the ITP.
    """
    source: List[str] = ["--specification", str(specification)]
    for name, path in (networks or {}).items():
        source.extend(["--network", f"{name}:{path}"])
    for name, path in (datasets or {}).items():
        source.extend(["--dataset", f"{name}:{path}"])
    for name, value in (parameters or {}).items():
        source.extend(["--parameter", f"{name}:{value}"])
    return _export(target, source, output_file, module_name)


def _export(
    target: ITP,
    source: List[str],
    output_file: Optional[str | Path],
    module_name: Optional[str],
) -> Optional[str]:
    """Runs `vehicle export`, given the options that say what to export."""
    # `--json` is needed for errors in the specification to be raised as a
    # `VehicleUserError`.
    args: List[str] = [
        "--json",
        "export",
        "--target",
        target._vehicle_option_name(),
        *source,
    ]
    if output_file is not None:
        args.extend(["--output", str(output_file)])
    if module_name is not None:
        args.extend(["--module-name", module_name])
    return session.execute_command(args)


__all__ = [
    "export",
    "export_as_assumptions",
    "ITP",
]
