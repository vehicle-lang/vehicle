"""
A specification, and the things that can be done with it: training with its
properties, searching them, verifying them and exporting them.

`Specification` is the simplest way to use Vehicle. It compiles the
specification as needed, into a cache that it manages, using the functions of
`vehicle_lang.training`, `vehicle_lang.searching`, `vehicle_lang.verification`
and `vehicle_lang.exporting`, which give more control over each step.
"""

import hashlib
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Generic, Mapping, Optional, Sequence, TypeVar

from . import exporting as _exporting
from .backend import (
    Backend,
    BackendName,
    OptimisationBackend,
    OptimisationBackendName,
    load_backend,
)
from .backend.abstract._samplers import ABCSampler
from .common._cache import Cache
from .common._cancellation import Cancellation
from .common._selection import Selector, parse_selectors
from .common._utils import VEHICLE_PATH
from .common.compiler.error import VehicleError
from .common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
)
from .common.progress import Run
from .common.progress._run import Execution
from .exporting import ITP
from .searching import SearchCache
from .searching._prepare import compile_search_into_cache, prepare_search
from .training import load_loss_functions
from .validation import validate
from .verification import _verify

__all__ = ["Specification", "SpecificationNotVerifiedError"]

# The name of the backend of a specification. It is covariant so that, e.g., a
# `Specification[Literal["pytorch"]]` is a `Specification[OptimisationBackendName]`,
# which is what training and searching require.
_Name = TypeVar("_Name", bound=BackendName, covariant=True)


@dataclass(eq=False)
class SpecificationNotVerifiedError(VehicleError):
    """
    Raised when a specification is exported as verified, but not all of its
    properties have been verified.
    """

    specification: Path

    def __str__(self) -> str:
        return (
            f"The specification '{self.specification}' cannot be exported, as "
            "not all of its properties have been verified with "
            "`Specification.verify`. Either verify them first, or export the "
            "specification with `Specification.export_as_assumptions`, which "
            "exports its properties as assumptions."
        )


class Specification(Generic[_Name]):
    """
    The main interface for interacting with a Vehicle specification.
    Once instantiated with the tensor library backend that the networks
    belong to, e.g. `Specification("spec.vcl", backend="pytorch")`, it provides
    access to all Vehicle's functionality such as training, search, verification
    and exports to ITPs.
    """

    def __init__(
        self,
        path: str | Path,
        *,
        backend: _Name,
        cache: Optional[str | Path] = None,
    ) -> None:
        """
        :param path: The location of the specification.
        :param backend: The name of the backend used to evaluate the
            specification: `"onnx"`, `"pytorch"` or `"tensorflow"`. Training
            and searching require a backend that can optimise, i.e.
            `"pytorch"` or `"tensorflow"`.
        :param cache: The folder in which the specification is compiled, and
            the results of verifying and searching it are kept. It must either
            not exist, be empty, or already contain a cache. Defaults to a
            folder under `VEHICLE_PATH` that is determined by the absolute path
            of the specification.

        :raises ValueError: If there is no backend with the name given.
        :raises ModuleNotFoundError: If the library of the backend named is
            not installed.
        """
        self._path = Path(path).absolute()
        self._backend_name = backend
        self._backend = load_backend(backend)
        self._cache = (
            Path(cache).absolute() if cache is not None else _default_cache(self._path)
        )

    @property
    def path(self) -> Path:
        """The absolute path of the specification."""
        return self._path

    @property
    def backend(self) -> _Name:
        """The name of the backend used to evaluate the specification."""
        return self._backend_name

    @property
    def cache(self) -> Path:
        """The folder in which the specification is compiled."""
        return self._cache

    def __repr__(self) -> str:
        return (
            f"Specification({str(self._path)!r}, backend={self._backend_name!r}, "
            f"cache={str(self._cache)!r})"
        )

    ############################################################################
    # Training

    def generate_loss_functions(
        self: "Specification[OptimisationBackendName]",
        *,
        logic: DifferentiableLogic = DL2DifferentiableLogic(),
        samplers: Optional[Mapping[str, ABCSampler[Any, Any]]] = None,
        parameters: Optional[Mapping[DeclarationName, Any]] = None,
    ) -> dict[str, Any]:
        """
        Generates a loss function for each declaration of the specification,
        as `vehicle_lang.training.load_loss_functions` does.

        :param logic: The differentiable logic that gives the losses.
        :param samplers: The samplers to use for the quantified variables, which
            must be for the library of the backend.
        :param parameters: The values of parameters in the specification, which
            are inlined into the loss functions and so must be booleans or
            numbers. The other parameters are arguments of the loss functions.

        :returns: The loss functions, keyed by the names of the declarations.
        :raises TypeError: If the backend cannot optimise.
        :raises VehicleUserError: If the specification cannot be compiled.
        """
        backend = _optimisation_backend(self._backend, "generate loss functions")
        return load_loss_functions(
            self._path,
            backend=backend,
            logic=logic,
            samplers=samplers,
            parameters=parameters,
        )

    ############################################################################
    # Searching

    def search(
        self: "Specification[OptimisationBackendName]",
        *,
        logic: DifferentiableLogic = DL2DifferentiableLogic(),
        samplers: Optional[Mapping[str, ABCSampler[Any, Any]]] = None,
        networks: Optional[Mapping[DeclarationName, Any]] = None,
        datasets: Optional[Mapping[DeclarationName, Any]] = None,
        parameters: Optional[Mapping[DeclarationName, Any]] = None,
        num_restarts: int = 1,
        select: Optional[Sequence[Selector]] = None,
    ) -> Run:
        """
        Searches for counterexamples to, and witnesses of, the properties of
        the specification, by gradient descent, as
        `vehicle_lang.searching.search` does. The specification is compiled
        for search when iteration starts, and the result of each property is
        written to the cache.

        :param logic: The differentiable logic whose losses are minimised.
        :param samplers: The samplers to use for the quantified variables, which
            must be for the library of the backend.
        :param networks: A map from the network names in the specification to the networks.
        :param datasets: A map from the dataset names in the specification to the datasets.
        :param parameters: A map from the parameter names in the specification to their values.
        :param num_restarts: The number of times to search for a witness of each query before giving up.
        :param select: The properties and queries to search, as for
            `vehicle_lang.searching.search`. The whole specification is still
            compiled, which clears the results of earlier searches.

        :returns: The run of the search.
        :raises TypeError: If the backend cannot optimise.
        :raises ValueError: If `num_restarts` is less than 1.
        :raises InvalidSelectorError: If a selector is not of the right form,
            or, when iteration starts, if it selects a property or query that
            does not exist.
        :raises VehicleUserError: When iteration starts, if the specification
            cannot be compiled.
        """
        backend = _optimisation_backend(self._backend, "search")
        if num_restarts < 1:
            raise ValueError(f"num_restarts must be at least 1, not {num_restarts}")
        selectors = parse_selectors(select)

        def start(cancellation: Cancellation) -> Execution:
            folder = Cache(self._cache)
            compile_search_into_cache(
                self._path, folder, logic=logic, cancellation=cancellation
            )
            return prepare_search(
                SearchCache(folder),
                backend,
                samplers,
                networks,
                datasets,
                parameters,
                num_restarts,
                selectors,
            )

        return Run(start)

    ############################################################################
    # Verifying

    def verify(
        self,
        *,
        solver: str | Path,
        networks: Optional[Mapping[DeclarationName, Any]] = None,
        datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
        parameters: Optional[Mapping[DeclarationName, Any]] = None,
        timeout: Optional[int] = None,
        solver_args: Sequence[str] = (),
        select: Optional[Sequence[Selector]] = None,
    ) -> Run:
        """
        Verifies the properties of the specification with a solver, as
        `vehicle_lang.verification.compile_queries` and
        `vehicle_lang.verification.verify` do. The specification is compiled
        to queries when iteration starts, and the result of each property is
        written to the cache, so that the specification can then be exported
        with `export`.

        :param solver: The path to the solver executable, or the name of the executable on the system path.
        :param networks: A map from the network names in the specification to
            the networks, as networks of the library of the backend or files
            containing them, or ONNX files.
        :param datasets: A map from the dataset names in the specification to files containing the datasets.
        :param parameters: A map from the parameter names in the specification to their values.
        :param timeout: The time limit for each query, in seconds.
        :param solver_args: Extra arguments to pass to the solver.
        :param select: The properties and queries to verify, as for
            `vehicle_lang.verification.verify`. The whole specification is
            still compiled, which clears the results of earlier runs, so use
            the functions of `vehicle_lang.verification` to verify it in
            several runs.

        :returns: The run of the verification.
        :raises VehicleError: When iteration starts, if the specification
            cannot be compiled, or the solver cannot be found, as for
            `vehicle_lang.verification.compile_queries` and
            `vehicle_lang.verification.verify`.
        :raises InvalidSelectorError: If a selector is not of the right form,
            or, when iteration starts, if it selects a property or query that
            does not exist.
        """
        selectors = parse_selectors(select)

        def start(cancellation: Cancellation) -> Execution:
            # The solver is found first, so that a missing solver is reported
            # before compiling.
            found = _verify.make_solver(solver, timeout, solver_args)
            cache = _verify.compile_queries(
                self._path,
                self._cache,
                self._backend,
                networks,
                datasets,
                parameters,
                cancellation,
            )
            return _verify.prepare_verification(
                cache, found, selectors, cancellation
            )

        return Run(start)

    ############################################################################
    # Exporting

    def export(
        self,
        target: ITP,
        *,
        output_file: Optional[str | Path] = None,
        module_name: Optional[str] = None,
    ) -> Optional[str]:
        """
        Exports the specification, which must have been verified by `verify`,
        to an interactive theorem prover (ITP), with its properties as proven
        facts, as `vehicle_lang.exporting.export` does.

        :param target: The ITP to export to.
        :param output_file: The location to write the exported code to. If not provided then the code is returned instead.
        :param module_name: Override the name of the exported module.

        :returns: The exported code, or `None` if it was written to `output_file`.
        :raises SpecificationNotVerifiedError: If not all of the properties of
            the specification have been verified.
        :raises ResourceIntegrityError: If the specification, networks or
            datasets have been moved or altered since they were verified.
        :raises VehicleUserError: If the specification cannot be exported to the ITP.
        """
        cache = Cache(self._cache).verification()
        if cache is None or not validate(cache):
            raise SpecificationNotVerifiedError(self._path)
        return _exporting.export(
            target, cache, output_file=output_file, module_name=module_name
        )

    def export_as_assumptions(
        self,
        target: ITP,
        *,
        networks: Optional[Mapping[DeclarationName, str | Path]] = None,
        datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
        parameters: Optional[Mapping[DeclarationName, Any]] = None,
        output_file: Optional[str | Path] = None,
        module_name: Optional[str] = None,
    ) -> Optional[str]:
        """
        Exports the specification to an interactive theorem prover (ITP), with
        its properties as assumptions, whether or not they have been verified,
        as `vehicle_lang.exporting.export_as_assumptions` does.

        :param target: The ITP to export to.
        :param networks: A map from the network names in the specification to files containing the networks.
        :param datasets: A map from the dataset names in the specification to files containing the datasets.
        :param parameters: A map from the parameter names in the specification to their values.
        :param output_file: The location to write the exported code to. If not provided then the code is returned instead.
        :param module_name: Override the name of the exported module.

        :returns: The exported code, or `None` if it was written to `output_file`.
        :raises VehicleUserError: If the specification cannot be exported to the ITP.
        """
        return _exporting.export_as_assumptions(
            target,
            self._path,
            networks=networks,
            datasets=datasets,
            parameters=parameters,
            output_file=output_file,
            module_name=module_name,
        )


def _default_cache(specification: Path) -> Path:
    """
    The cache of a specification when none is given, which is determined by
    its absolute path, so that specifications with the same name in different
    folders have different caches.
    """
    digest = hashlib.sha256(str(specification).encode("utf-8")).hexdigest()[:16]
    return VEHICLE_PATH / "caches" / f"{specification.stem}-{digest}"


def _optimisation_backend(backend: Backend[Any], task: str) -> OptimisationBackend[Any]:
    """
    The backend, which must be able to optimise, as checked by the type
    checker for typed code.

    :raises TypeError: If the backend cannot optimise.
    """
    if not isinstance(backend, OptimisationBackend):
        raise TypeError(
            f"Cannot {task} with the {backend._library_name()} backend, as it "
            "cannot optimise. Create the specification with a backend that "
            'can, e.g. `backend="pytorch"`.'
        )
    return backend
