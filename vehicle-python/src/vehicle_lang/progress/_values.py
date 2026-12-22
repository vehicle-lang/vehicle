"""
The values of the quantified variables of a specification, as given in the
witnesses and counterexamples found by `verify` and `search`.
"""

from dataclasses import dataclass
from typing import Any, Callable, Dict, Generic, Sequence, TypeVar, Union

from typing_extensions import TypeAlias

from ..common.compiler._haskell.resource import (
    PlainTensor,
    RecordTensor,
    TensorOfRecords,
    TensorRepresentation,
)
from ..common.compiler.error import VehicleInternalError

# The type of the tensors in the values, which is
# `vehicle_lang.common.compiler._haskell.data.DenseTensor` for `verify`, and
# the tensor type of the backend, e.g. `torch.Tensor`, for `search`.
V = TypeVar("V")

# The value of a variable whose type is a record annotated with `@tensor`,
# given by the value of each field.
RecordValue: TypeAlias = Dict[str, V]

# The value of a variable: a tensor, of which a scalar is the zero-dimensional
# case, or a record.
WitnessValue: TypeAlias = Union[V, RecordValue[V]]


@dataclass(frozen=True)
class QuantifiedVariableAssignment(Generic[V]):
    """A quantified variable assignment in a witness or counterexample."""

    # The name of the variable's type as it would be written in the
    # specification, e.g. `Image` for a variable declared as `x : Image`, where
    # `type Image = Tensor Real [28, 28]`. The type of a variable without a
    # type annotation is the type inferred for it, e.g. `Tensor Real [28, 28]`
    # or `Real`, and the type of a record variable is the name of the record.
    type_name: str
    value: WitnessValue[V]


@dataclass(eq=False)
class ReconstructionError(VehicleInternalError):
    """
    Raised when the values of the quantified variables in a witness or
    counterexample cannot be reconstructed, which indicates a bug in Vehicle.
    """


def witness_value(
    name: str,
    representation: TensorRepresentation[Any],
    value: V,
    unstack: Callable[[V], Sequence[V]],
) -> WitnessValue[V]:
    """
    Converts the value of a variable back into the form that the variable had
    in the specification, e.g. a record.

    :param name: the name of the variable, for error messages.
    :param representation: the representation of the variable.
    :param value: the value of the variable, as a tensor.
    :param unstack: splits a tensor along its first dimension.
    :raises ReconstructionError: if the value does not match the representation.
    """
    if isinstance(representation, PlainTensor):
        return value
    if isinstance(representation, TensorOfRecords):
        # Quantifying over a tensor of records is rejected by the type-checker.
        raise ReconstructionError(
            f"the variable {name} is a tensor of records, which is not yet supported"
        )
    assert isinstance(representation, RecordTensor)
    # The first dimension of the tensor indexes the fields of the record.
    fields = unstack(value)
    if len(fields) != len(representation.fields):
        raise ReconstructionError(
            f"the value of the record variable {name} has {len(fields)} fields "
            f"but its type has {len(representation.fields)}"
        )
    record: RecordValue[V] = {}
    for (field_name, field_representation), field_value in zip(
        representation.fields, fields
    ):
        if not isinstance(field_representation, PlainTensor):
            raise ReconstructionError(
                f"the record variable {name} has a field {field_name} that is "
                "itself a record, which is not yet supported"
            )
        record[field_name] = field_value
    return record
