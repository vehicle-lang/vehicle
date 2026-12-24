"""
The networks that a specification is verified with.

Each network may be given as an ONNX file, or, with a backend, e.g. the
PyTorch backend, as a network of the backend's library, e.g. a PyTorch module,
or as the path to a file containing one, e.g. `network.pt2`.

The solver is given the networks as ONNX files, and so any network that is not
already an ONNX file is converted to one, in the folder `.vcl-networks` of the
verification cache, before the specification is compiled. The cache refers to
the converted networks, so that it can be validated later, and the witnesses
found by the solver are checked by evaluating these ONNX files.
"""

import shutil
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, List, Mapping, Sequence, Tuple

from ..backend import Backend
from ..backend.onnx.reference import ONNXReferenceBackend
from ..common._cache import Cache, VerificationCache
from ..common._cancellation import Cancellation
from ..common._integrity import check_resources_integrity
from ..common.compiler._haskell.data import TensorShape
from ..common.compiler._haskell.resource import (
    MultiModal,
    TensorRepresentation,
    UniModal,
)
from ..common.compiler.error import VehicleError
from ..common.compiler.list import list_entities
from ..common.compiler.typing import DeclarationName

################################################################################
# Errors


@dataclass(eq=False)
class UnsupportedNetworkError(VehicleError):
    """
    Raised when a network is neither an ONNX file, nor a network of the
    backend's library, nor a file containing one.
    """

    name: DeclarationName
    network: Any
    library: str
    extensions: Sequence[str]

    def __str__(self) -> str:
        extensions = ", ".join(f"'{extension}'" for extension in self.extensions)
        if isinstance(self.network, (str, Path)):
            return (
                f"The file '{self.network}' given for the network '{self.name}' "
                f"cannot be verified with the {self.library} backend, which "
                f"accepts files with the extensions {extensions}."
            )
        return (
            f"The value given for the network '{self.name}', of type "
            f"'{type(self.network).__qualname__}', is not a network of the "
            f"{self.library} library, so it cannot be verified with the "
            f"{self.library} backend. Either give a network of that library or "
            f"the path to a file with one of the extensions {extensions}, or "
            "verify with the backend of the network's library."
        )


@dataclass(eq=False)
class UnknownNetworkShapeError(VehicleError):
    """
    Raised when a network must be converted to ONNX, but the shape of one of
    its inputs is not known from the specification.
    """

    name: DeclarationName
    library: str

    def __str__(self) -> str:
        return (
            f"The {self.library} network '{self.name}' must be converted to ONNX "
            "to be verified, which requires the shapes of its inputs, but they "
            "are not known from its type in the specification. Either give "
            "values for the parameters that its type depends on, or convert "
            "it to ONNX yourself and give the path to the ONNX file."
        )


@dataclass(eq=False)
class OutputFolderNotAVerificationCacheError(VehicleError):
    """
    Raised when the networks would be converted into a folder that contains
    files other than a verification cache.
    """

    folder: Path

    def __str__(self) -> str:
        return (
            f"The folder '{self.folder}' is not empty, and does not contain a "
            "verification cache, so it cannot be used as one."
        )


################################################################################
# Networks


def resolve_networks(
    specification: Path,
    backend: Backend[Any],
    networks: Mapping[DeclarationName, Any],
    datasets: Mapping[DeclarationName, str | Path],
    parameters: Mapping[DeclarationName, Any],
    cache: Cache,
    cancellation: Cancellation,
) -> Dict[DeclarationName, Path]:
    """
    The ONNX file of each network given for a specification, keyed by its name,
    converting the networks that are not ONNX files to ONNX in the
    verification cache, which is to be compiled into the given cache.

    :raises UnsupportedNetworkError: if a network is neither an ONNX file, nor
        a network of the backend's library, nor a file that the backend can
        load.
    :raises UnknownNetworkShapeError: if a network must be converted, but the
        shapes of its inputs are not known.
    :raises OutputFolderNotAVerificationCacheError: if a network must be
        converted, but the folder contains files other than a verification
        cache.
    :raises Cancelled: if compiling is cancelled.
    """
    onnx_extensions = ONNXReferenceBackend()._network_file_extensions()
    extensions = list(
        dict.fromkeys([*onnx_extensions, *backend._network_file_extensions()])
    )

    files: Dict[DeclarationName, Path] = {}
    to_convert: List[Tuple[DeclarationName, Any]] = []
    for name, network in networks.items():
        if isinstance(network, (str, Path)):
            path = Path(network).absolute()
            if path.suffix in onnx_extensions:
                files[name] = path
            elif path.suffix in extensions:
                to_convert.append((name, backend._load_network(path)))
            else:
                raise UnsupportedNetworkError(
                    name, network, backend._library_name(), extensions
                )
        elif backend._is_network(network):
            to_convert.append((name, network))
        else:
            raise UnsupportedNetworkError(
                name, network, backend._library_name(), extensions
            )

    if to_convert:
        folder = _prepare_networks_folder(cache)
        shapes = _input_shapes(specification, files, datasets, parameters, cancellation)
        for name, network in to_convert:
            cancellation.raise_if_cancelled()
            if name not in shapes:
                raise UnknownNetworkShapeError(name, backend._library_name())
            file = folder / f"{name}.onnx"
            backend._export_model_to_onnx(network, shapes[name], file)
            files[name] = file

    return files


def load_cached_networks(cache: VerificationCache) -> Dict[DeclarationName, Any]:
    """
    The networks of a verification cache, which are the ONNX files that it was
    compiled with, loaded with the ONNX backend and keyed by their names.

    :raises VerificationCacheError: if the cache index cannot be read.
    :raises ResourceIntegrityError: if any of the resources used to compile the
        cache have been moved or altered.
    """
    index = cache.read_index()
    check_resources_integrity(index.resourcesIntegrityInfo)
    backend = ONNXReferenceBackend()
    files = {
        summary.name: Path(summary.filePath)
        for summary in index.resourcesIntegrityInfo.networkSummaries
    }
    return {name: backend._load_network(file) for name, file in files.items()}


def _prepare_networks_folder(cache: Cache) -> Path:
    """
    Creates an empty folder for the converted networks in the verification
    cache, as long as the folder of the cache is one that Vehicle may compile
    to, i.e. it does not exist, is empty, or contains a cache, whether for
    verification or for search, as `prepareCacheFolder` requires.
    """
    folder = cache.networks_folder
    if cache.folder.exists():
        others = [entry for entry in cache.folder.iterdir() if entry != folder]
        if not cache.folder.is_dir() or (others and not cache.is_cache()):
            raise OutputFolderNotAVerificationCacheError(cache.folder)
    if folder.exists():
        shutil.rmtree(folder)
    folder.mkdir(parents=True)
    return folder


def _input_shapes(
    specification: Path,
    onnx_files: Mapping[DeclarationName, Path],
    datasets: Mapping[DeclarationName, str | Path],
    parameters: Mapping[DeclarationName, Any],
    cancellation: Cancellation,
) -> Dict[DeclarationName, Sequence[TensorShape]]:
    """
    The shapes of the inputs of each network whose shapes are known from the
    specification and the values of its resources, including the network's
    batch dimensions, each of which has size 1.
    """
    summary = list_entities(
        specification,
        networks=onnx_files,
        datasets=datasets,
        parameters=parameters,
        cancellation=cancellation,
    )
    shapes: Dict[DeclarationName, Sequence[TensorShape]] = {}
    for network in summary.networks:
        input_type = network.networkType.networkInputType
        representations: List[TensorRepresentation[Any]]
        if isinstance(input_type, UniModal):
            representations = [input_type.representation]
        else:
            assert isinstance(input_type, MultiModal)
            representations = [r for _, r in input_type.representations]
        batch = (1,) * network.batchDimensions
        try:
            shapes[network.name] = [batch + r.shape for r in representations]
        except ValueError:
            continue
    return shapes
