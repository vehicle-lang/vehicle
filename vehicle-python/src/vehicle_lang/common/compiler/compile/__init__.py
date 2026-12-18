from pathlib import Path
from typing import Any, Iterable, List, Mapping, Optional

from .._utils import merge_parameters
from ..bindings import session as session
from ..typing import ITP, DeclarationName, DifferentiableLogic, QueryFormat


def compile(
    specification: str | Path,
    *,
    target: DifferentiableLogic | QueryFormat | ITP,
    output_file: str | Path,
    declarations: Optional[Iterable[DeclarationName]] = None,
    networks: Optional[Mapping[DeclarationName, str | Path]] = None,
    datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
    parameters: Optional[Mapping[DeclarationName, Any]] = None,
    module_name: Optional[str] = None,
    cache: Optional[str | Path] = None,
) -> None:
    """
    Compile a Vehicle specification to a loss function, to queries for a solver,
    or to code for an interactive theorem prover (ITP).

    :param specification: The path to the Vehicle specification file to compile.
    :param target: What to compile to: a differentiable logic for a loss function (written as JSON), a query format for queries (e.g. `QueryFormat.VNNLib`), or an ITP.
    :param output_file: The location to write the output to, which is a folder when compiling to queries.
    :param declarations: The names of the declarations to compile, defaults to all declarations.
    :param networks: A map from the network names in the specification to files containing the networks. Not supported for loss functions.
    :param datasets: A map from the dataset names in the specification to files containing the datasets. Not supported for loss functions.
    :param parameters: A map from the parameter names in the specification to the values to be used in compilation.
    :param module_name: Override the name of the exported module. Only supported for ITPs.
    :param cache: The location of the verification cache. Only supported for ITPs.

    :raises VehicleUserError: If the specification cannot be compiled.
    :raises ValueError: If an argument is provided that the target does not support.
    """
    parameters = parameters or {}
    unsupported: dict[str, Any] = {}
    if isinstance(target, DifferentiableLogic):
        command = ["loss", "--logic", target._vehicle_option_name()]
        parameters = merge_parameters(target, parameters)
        unsupported = {
            "networks": networks,
            "datasets": datasets,
            "module_name": module_name,
            "cache": cache,
        }
    elif isinstance(target, QueryFormat):
        command = ["queries", "--format", target._vehicle_option_name()]
        unsupported = {"module_name": module_name, "cache": cache}
    else:
        command = ["itp", "--target", target._vehicle_option_name()]

    for argument, value in unsupported.items():
        if value:
            raise ValueError(
                f"The argument `{argument}` is not supported when compiling to "
                f"{target._vehicle_option_name()}."
            )

    # `--json` is needed for errors in the specification to be raised as a
    # `VehicleUserError`.
    args: List[str] = [
        "--json",
        "compile",
        *command,
        "--specification",
        str(specification),
        "--output",
        str(output_file),
    ]
    for declaration_name in declarations or ():
        args.extend(["--declaration", declaration_name])
    for network_name, network_path in (networks or {}).items():
        args.extend(["--network", f"{network_name}:{network_path}"])
    for dataset_name, dataset_path in (datasets or {}).items():
        args.extend(["--dataset", f"{dataset_name}:{dataset_path}"])
    for parameter_name, parameter_value in parameters.items():
        args.extend(["--parameter", f"{parameter_name}:{parameter_value}"])
    if module_name is not None:
        args.extend(["--module-name", module_name])
    if cache is not None:
        args.extend(["--cache", str(cache)])

    session.execute_command(args)


__all__ = [
    "compile",
]
