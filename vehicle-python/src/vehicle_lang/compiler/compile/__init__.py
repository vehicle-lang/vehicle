from pathlib import Path
from typing import Any, Iterable, List, Optional

from ...common.error import VehicleInternalError
from ...common.typing import ITP, DeclarationName, DifferentiableLogic, QueryFormat
from ..bindings import session as session


def compile_specification(
    path: str | Path,
    target: DifferentiableLogic | QueryFormat | ITP,
    output_file: str | Path,
    declarations: Optional[Iterable[DeclarationName]] = None,
    networks: dict[DeclarationName, str | Path] | None = None,
    datasets: dict[DeclarationName, str | Path] | None = None,
    parameters: dict[DeclarationName, Any] | None = None,
    module_name: Optional[str] = None,
    cache: Optional[str | Path] = None,
) -> str:
    """
    Compile a Vehicle specification to a target language

    :param specification: The path to the Vehicle specification file to compile.
    :param target: The target language to compile to (e.g. QueryFormat.Marabou).
    :param output_file: Output location for the compiled file(s).
    :param declarations: The names of the declarations to compile, defaults to all declarations.
    :param networks: A map from the network names in the specification to files containing the networks.
    :param datasets: A map from the dataset names in the specification to files containing the datasets.
    :param parameters: A map from the parameter names in the specification to the values to be used in compilation.
    :param module_name: Override the name of the exported module (for ITP targets).
    :param cache: The location of the verification cache for ITP compilation.
    """

    if networks is None:
        networks = {}
    if datasets is None:
        datasets = {}
    if parameters is None:
        parameters = {}

    args: List[str] = [
        "compile",
        target._vehicle_option_name(),
        "--specification",
        str(path),
    ]

    # Add declarations if specified
    if declarations is not None:
        for declaration_name in set(declarations):
            args.extend(["--declaration", declaration_name])

    # Add networks, datasets, and parameters
    for network_name, network_path in networks.items():
        args.extend(["--network", f"{network_name}:{network_path}"])

    for dataset_name, dataset_path in datasets.items():
        args.extend(["--dataset", f"{dataset_name}:{dataset_path}"])

    for parameter_name, parameter_value in parameters.items():
        args.extend(["--parameter", f"{parameter_name}:{parameter_value}"])

    # Add output file
    args.extend(["--output", str(output_file)])

    # Add module name if specified
    if module_name is not None:
        args.extend(["--module-name", module_name])

    # Add cache if specified
    if cache is not None:
        args.extend(["--cache", str(cache)])

    # Call Vehicle
    out = session.execute_command(args)
    if not out:
        raise VehicleInternalError("Vehicle produced no output")
    return out


def call_vehicle(args: list[str]) -> str:
    # Call Vehicle
    out = session.execute_command(args)
    if not out:
        raise VehicleInternalError("Vehicle produced no output")
    return out


__all__ = [
    "compile_specification",
    "call_vehicle",
]
