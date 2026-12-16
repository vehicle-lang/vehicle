from typing import List

from ..compiler.bindings import session as session
from ..compiler.bindings.session.error import VehicleSessionClosed, VehicleSessionUsed
from ..compiler.compile import call_vehicle, compile_specification
from ..compiler.list import list_entities
from ..compiler.typecheck import (
    SecondaryTypeSystem,
    typecheck,
    typecheck_with_typesystem,
)
from . import translation
from ._version import VERSION
from .error import VehicleError, VehicleInternalError, VehicleUserError
from .export import export_to_solver
from .typing import (
    CustomDifferentiableLogic,
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
    ExportTarget,
    LossBackend,
    QLLAdditiveDifferentiableLogic,
    QuantifiedVariableName,
    QueryFormat,
    VehicleDifferentiableLogic,
)
from .validate import validate
from .verify import (
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    PropertyStart,
    QueryAddress,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    VerificationFinish,
    VerificationStart,
    verify,
    verify_async,
    verify_iter,
)

__all__: List[str] = [
    "VERSION",
    # Typecheck
    "SecondaryTypeSystem",
    "typecheck",
    "typecheck_with_typesystem",
    # Compile
    "compile_specification",
    # Loss helpers
    "translation",
    # Call Vehicle
    "call_vehicle",
    # Verify
    "verify",
    "verify_async",
    "verify_iter",
    "PropertyAddress",
    "QueryAddress",
    "ProgressEvent",
    "VerificationStart",
    "VerificationFinish",
    "MultiPropertyStart",
    "MultiPropertyFinish",
    "PropertyStart",
    "PropertyFinish",
    "QueryStart",
    "QueryFinish",
    "QuerySkipped",
    "QueryError",
    # Validate,
    "validate",
    # Export
    "export_to_solver",
    # List
    "list_entities",
    # Session
    "session",
    # Error types
    "VehicleError",
    "VehicleSessionClosed",
    "VehicleSessionUsed",
    "VehicleInternalError",
    "VehicleUserError",
    # Argument types
    "DeclarationName",
    "QuantifiedVariableName",
    "DifferentiableLogic",
    "VehicleDifferentiableLogic",
    "DL2DifferentiableLogic",
    "QLLAdditiveDifferentiableLogic",
    "CustomDifferentiableLogic",
    "LossBackend",
    "QueryFormat",
    "ExportTarget",
]
