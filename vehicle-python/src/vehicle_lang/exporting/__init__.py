"""Exporting verified specifications to interactive theorem provers."""

from pathlib import Path
from typing import List, Optional

from ..common.compiler.bindings import session
from ..common.compiler.typing import ITP as ITP


def export(
    target: ITP,
    *,
    cache: str | Path,
    output_file: Optional[str | Path] = None,
    module_name: Optional[str] = None,
) -> Optional[str]:
    """
    Export a specification that has been verified to an interactive theorem
    prover (ITP), using the results in its verification cache.

    The specification, networks, datasets and parameters are all read from the
    cache. To export a specification that has not been verified, run
    `vehicle export` with `--specification` instead.

    :param target: The ITP to export to.
    :param cache: The location of the verification cache.
    :param output_file: The location to write the exported code to. If not provided then the code is returned instead.
    :param module_name: Override the name of the exported module.

    :returns: The exported code, or `None` if it was written to `output_file`.

    :raises VehicleUserError: If the specification cannot be exported to the ITP.
    :raises VehicleInternalError: If the verification cache cannot be read.
    """
    # `--json` is needed for errors in the specification to be raised as a
    # `VehicleUserError`.
    args: List[str] = [
        "--json",
        "export",
        "--target",
        target._vehicle_option_name(),
        "--cache",
        str(cache),
    ]
    if output_file is not None:
        args.extend(["--output", str(output_file)])
    if module_name is not None:
        args.extend(["--module-name", module_name])

    return session.execute_command(args)


__all__ = [
    "export",
    "ITP",
]
