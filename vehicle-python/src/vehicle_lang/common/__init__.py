from typing import List

from ..compiler.bindings.session.error import VehicleSessionClosed, VehicleSessionUsed
from ..compiler.compile import compile
from ..compiler.list import list_entities
from ..compiler.typecheck import (
    SecondaryTypeSystem,
    typecheck,
    typecheck_with_typesystem,
)
from ._validate import validate
from ._verify import (
    AlteredResourcesError,
    CounterexampleFound,
    Falsified,
    InvalidSpecificationError,
    MissingResourcesError,
    MultiPropertyFinish,
    MultiPropertyStart,
    NoCounterexampleExists,
    NoWitnessExists,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    PropertyResult,
    PropertyStart,
    QuantifiedVariableAssignment,
    QueryAddress,
    QueryError,
    QueryFailure,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    QueryVariableAssignment,
    RecordValue,
    ResourceIntegrityError,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverFailureKind,
    SolverNotFoundError,
    SolverNotSupportedError,
    SolverReturnedUnknown,
    SolverTimedOut,
    VerificationCacheError,
    VerificationFinish,
    VerificationStart,
    Verified,
    WitnessFound,
    WitnessValue,
    WorkerCrashed,
    verify,
    verify_async,
    verify_iter,
)
from ._version import VERSION
from .error import VehicleError, VehicleInternalError, VehicleUserError
from .export import export_to_itp
from .typing import (
    ITP,
    CustomDifferentiableLogic,
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
    QLLAdditiveDifferentiableLogic,
    QueryFormat,
    VehicleDifferentiableLogic,
)

__all__: List[str] = [
    "VERSION",
    # Typecheck
    "SecondaryTypeSystem",
    "typecheck",
    "typecheck_with_typesystem",
    # Compile
    "compile",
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
    # Query failures
    "QueryFailure",
    "SolverAssignmentInvalid",
    "SolverFailed",
    "SolverFailureKind",
    "SolverReturnedUnknown",
    "SolverTimedOut",
    "WorkerCrashed",
    # Results of properties
    "PropertyResult",
    "Verified",
    "Falsified",
    "WitnessFound",
    "NoCounterexampleExists",
    "CounterexampleFound",
    "NoWitnessExists",
    "QuantifiedVariableAssignment",
    "QueryVariableAssignment",
    "RecordValue",
    "WitnessValue",
    # Verification errors
    "AlteredResourcesError",
    "InvalidSpecificationError",
    "MissingResourcesError",
    "ResourceIntegrityError",
    "SolverNotFoundError",
    "SolverNotSupportedError",
    "VerificationCacheError",
    # Validate
    "validate",
    # Export
    "export_to_itp",
    # List
    "list_entities",
    # Error types
    "VehicleError",
    "VehicleSessionClosed",
    "VehicleSessionUsed",
    "VehicleInternalError",
    "VehicleUserError",
    # Argument types
    "DeclarationName",
    "DifferentiableLogic",
    "VehicleDifferentiableLogic",
    "DL2DifferentiableLogic",
    "QLLAdditiveDifferentiableLogic",
    "CustomDifferentiableLogic",
    "QueryFormat",
    "ITP",
]
