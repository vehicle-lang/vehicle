"""
Reconstructs the values of the variables in a specification (the user
variables) from the values that a solver assigned to the variables of a query
(the inputs and outputs of the networks).

During compilation the user variables are eliminated one at a time, and each
elimination is recorded in the plan as a `CompilationStep`. The values of the
variables are reconstructed by replaying those steps in order, starting from
the solver's assignment.

Variables are identified by their de Bruijn level (`SliceVariable`), and every
tensor variable is accompanied by variables for each of its slices. See
`NestedSliceVariable`.
"""

from dataclasses import dataclass
from fractions import Fraction
from typing import (
    Callable,
    Dict,
    Iterable,
    List,
    Mapping,
    Optional,
    Sequence,
    Tuple,
    Union,
)

from typing_extensions import TypeAlias

from ..common.compiler._haskell.data import (
    ConstantTensor,
    DenseTensor,
    RatTensor,
    TensorShape,
    tensor_values,
)
from ..common.compiler._haskell.resource import (
    PlainTensor,
    RecordTensor,
    TensorOfRecords,
    TensorRepresentation,
)
from ..common.compiler._haskell.verification import (
    CompilationStep,
    NestedSliceVariable,
    QuerySetVariables,
    ReconstructTensorVariable,
    SliceBounds,
    SliceVariable,
    SolveEquality,
    SolveInequalities,
    Sparse,
)
from ..common.compiler.error import VehicleInternalError
from ._solver import QueryVariableAssignment

################################################################################
# Values of the quantified variables

# The value of a variable of a record type, given by the value of each field.
RecordValue: TypeAlias = Dict[str, DenseTensor]

# The value of a variable: a tensor, of which a scalar is the zero-dimensional
# case, or a record.
WitnessValue: TypeAlias = Union[DenseTensor, RecordValue]


@dataclass(frozen=True)
class QuantifiedVariableAssignment:
    """A quantified variable assignment in a witness or counterexample."""

    # The name of the variable's type as it would be written in the
    # specification, e.g. `Image` for a variable declared as `x : Image`, where
    # `type Image = Tensor Real [28, 28]`. The type of a variable without a
    # type annotation is the type inferred for it, e.g. `Tensor Real [28, 28]`
    # or `Real`, and the type of a record variable is the name of the record.
    type_name: str
    value: WitnessValue


@dataclass(eq=False)
class ReconstructionError(VehicleInternalError):
    """
    Raised when the values of the user variables cannot be reconstructed,
    which indicates a bug in Vehicle.
    """


################################################################################
# Tensors
#
# All tensors are stored densely in row-major order while reconstructing.

_Assignment: TypeAlias = Dict[SliceVariable, DenseTensor]


def _size(shape: TensorShape) -> int:
    size = 1
    for dimension in shape:
        size *= dimension
    return size


def _dense(tensor: RatTensor) -> DenseTensor:
    if isinstance(tensor, DenseTensor):
        return tensor
    assert isinstance(tensor, ConstantTensor)
    return DenseTensor(tensor.shape, tensor_values(tensor))


def _scalar(value: Fraction) -> DenseTensor:
    return DenseTensor((), (value,))


def _map(f: Callable[[Fraction], Fraction], tensor: DenseTensor) -> DenseTensor:
    return DenseTensor(tensor.shape, tuple(f(x) for x in tensor.values))


def _zip_with(
    f: Callable[[Fraction, Fraction], Fraction], xs: DenseTensor, ys: DenseTensor
) -> DenseTensor:
    """
    Combines two tensors element-wise. As with `zipWithTensor` in the Haskell
    implementation, a tensor with a single element is used for every element
    of the other.
    """
    if len(xs.values) == len(ys.values):
        return DenseTensor(xs.shape, tuple(map(f, xs.values, ys.values)))
    if len(ys.values) == 1:
        return DenseTensor(xs.shape, tuple(f(x, ys.values[0]) for x in xs.values))
    if len(xs.values) == 1:
        return DenseTensor(ys.shape, tuple(f(xs.values[0], y) for y in ys.values))
    raise ReconstructionError(
        f"cannot combine tensors of shapes {list(xs.shape)} and {list(ys.shape)}"
    )


def _at(tensor: DenseTensor, index: int) -> DenseTensor:
    shape = tensor.shape[1:]
    stride = _size(shape)
    return DenseTensor(shape, tensor.values[index * stride : (index + 1) * stride])


def _stack(element_shape: TensorShape, tensors: Sequence[DenseTensor]) -> DenseTensor:
    values = tuple(v for tensor in tensors for v in tensor.values)
    return DenseTensor((len(tensors), *element_shape), values)


def _unstack(tensor: DenseTensor) -> List[DenseTensor]:
    if not tensor.shape:
        return []
    return [_at(tensor, i) for i in range(tensor.shape[0])]


################################################################################
# Slice variables


def _number_of_slice_variables(shape: TensorShape) -> int:
    """The number of variables for a tensor of the given shape and its slices."""
    total, size = 1, 1
    for dimension in shape:
        size *= dimension
        total += size
    return total


def _child_variables(
    variable: NestedSliceVariable,
) -> Optional[List[NestedSliceVariable]]:
    """The variables for the immediate slices of a tensor variable, if any."""
    representation = variable.nestedTensorRep
    children: List[TensorRepresentation[TensorShape]]
    if isinstance(representation, PlainTensor):
        if not representation.dimensions:
            return None
        element = PlainTensor(representation.elementType, representation.dimensions[1:])
        children = [element] * representation.dimensions[0]
    elif isinstance(representation, TensorOfRecords):
        first, *rest = representation.dimensions
        child: TensorRepresentation[TensorShape] = (
            TensorOfRecords(tuple(rest), representation.element)
            if rest
            else representation.element
        )
        children = [child] * first
    else:
        assert isinstance(representation, RecordTensor)
        children = [field for _, field in representation.fields]
    result: List[NestedSliceVariable] = []
    start = variable.nestedStartingVariable + 1
    for child in children:
        result.append(NestedSliceVariable(child, start))
        start += _number_of_slice_variables(child.shape)
    return result


################################################################################
# Reconstruction steps


def _lookup(
    assignment: _Assignment, variable: SliceVariable, target: SliceVariable
) -> DenseTensor:
    try:
        return assignment[variable]
    except KeyError:
        raise ReconstructionError(
            f"when reconstructing variable {target}, "
            f"unable to find the value of variable {variable}"
        ) from None


def _evaluate(
    assignment: _Assignment, expression: Sparse, target: SliceVariable
) -> DenseTensor:
    result = _dense(expression.constantValue)
    for variable, coefficient in expression.coefficients:
        value = _lookup(assignment, variable, target)
        result = _zip_with(lambda x, y: x + coefficient * y, result, value)
    return result


def _solve_equality(
    assignment: _Assignment, variable: NestedSliceVariable, expression: Sparse
) -> Iterable[Tuple[SliceVariable, DenseTensor]]:
    """The variable, and each of its slices, takes the value of the expression."""

    def go(
        value: DenseTensor, var: NestedSliceVariable
    ) -> Iterable[Tuple[SliceVariable, DenseTensor]]:
        yield var.nestedStartingVariable, value
        for index, child in enumerate(_child_variables(var) or []):
            yield from go(_at(value, index), child)

    value = _evaluate(assignment, expression, variable.nestedStartingVariable)
    return list(go(value, variable))


def _combine_relations(r1: str, r2: str) -> str:
    return "Strict" if "Strict" in (r1, r2) else "NonStrict"


def _solve_inequalities(
    assignment: _Assignment, variable: SliceVariable, bounds: SliceBounds
) -> Iterable[Tuple[SliceVariable, DenseTensor]]:
    """
    The variable takes a value that lies within its bounds.
    """
    lower: Optional[Tuple[str, DenseTensor]] = None
    for lower_bound in bounds.lowerBounds:
        value = _evaluate(assignment, lower_bound.lowerBoundValue, variable)
        rel = lower_bound.lowerBoundRel
        lower = (
            (rel, value)
            if lower is None
            else (
                _combine_relations(lower[0], rel),
                _zip_with(max, lower[1], value),
            )
        )
    upper: Optional[Tuple[str, DenseTensor]] = None
    for upper_bound in bounds.upperBounds:
        value = _evaluate(assignment, upper_bound.upperBoundValue, variable)
        rel = upper_bound.upperBoundRel
        upper = (
            (rel, value)
            if upper is None
            else (
                _combine_relations(upper[0], rel),
                _zip_with(min, upper[1], value),
            )
        )

    if lower is None and upper is None:
        result = _scalar(Fraction(0))
    elif upper is None:
        assert lower is not None
        result = _map(lambda x: x + 1, lower[1])
    elif lower is None:
        result = _map(lambda x: x - 1, upper[1])
    else:
        both_non_strict = lower[0] == "NonStrict" and upper[0] == "NonStrict"

        def midpoint(lo: Fraction, hi: Fraction) -> Fraction:
            if lo < hi or (lo == hi and both_non_strict):
                return (lo + hi) / 2
            raise ReconstructionError(
                f"when reconstructing variable {variable}, there is no value "
                f"between its lower bound {lo} and its upper bound {hi}"
            )

        result = _zip_with(midpoint, lower[1], upper[1])
    return [(variable, result)]


def _reconstruct_tensor(
    assignment: _Assignment, variable: NestedSliceVariable, depth: str
) -> Iterable[Tuple[SliceVariable, DenseTensor]]:
    """
    The variable is the stack of its slices, which are themselves the stacks
    of their slices, down to the given depth.
    """
    target = variable.nestedStartingVariable
    rank = len(variable.nestedTensorRep.shape)
    depth_to_reconstruct = 1 if depth == "OneDimension" else rank
    values: List[Tuple[SliceVariable, DenseTensor]] = []

    def go(remaining: int, var: NestedSliceVariable) -> DenseTensor:
        slice_variable = var.nestedStartingVariable
        if remaining == 0:
            value = _lookup(assignment, slice_variable, target)
        else:
            children = _child_variables(var)
            if children is None:
                raise ReconstructionError(
                    f"when reconstructing variable {target}, expected a tensor "
                    f"with at least {depth_to_reconstruct} dimensions but found "
                    f"one with {rank} dimensions"
                )
            elements = [go(remaining - 1, child) for child in children]
            value = _stack(var.nestedTensorRep.shape[1:], elements)
        values.append((slice_variable, value))
        return value

    go(depth_to_reconstruct, variable)
    return values


def _apply_step(assignment: _Assignment, step: CompilationStep) -> None:
    if isinstance(step, SolveEquality):
        values = _solve_equality(assignment, step.variable, step.expression)
    elif isinstance(step, SolveInequalities):
        values = _solve_inequalities(assignment, step.variable, step.bounds)
    elif isinstance(step, ReconstructTensorVariable):
        values = _reconstruct_tensor(assignment, step.variable, step.depth)
    else:
        raise VehicleInternalError(f"unknown compilation step {step}")
    assignment.update(values)


def _user_variable_value(
    name: str, representation: TensorRepresentation[TensorShape], value: DenseTensor
) -> WitnessValue:
    """
    Converts the value of a user variable back into the form that the variable
    had in the specification, e.g. a record.
    """
    if isinstance(representation, PlainTensor):
        return value
    if isinstance(representation, TensorOfRecords):
        # Quantifying over a tensor of records is rejected by the type-checker.
        raise ReconstructionError(
            f"the variable {name} is a tensor of records, which is not yet supported"
        )
    assert isinstance(representation, RecordTensor)
    fields = _unstack(value)
    if len(fields) != len(representation.fields):
        raise ReconstructionError(
            f"the value of the record variable {name} has {len(fields)} fields "
            f"but its type has {len(representation.fields)}"
        )
    record: RecordValue = {}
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


def reconstruct_variables(
    variables: QuerySetVariables,
    query_variable_mapping: Mapping[str, SliceVariable],
    steps: Sequence[CompilationStep],
    query_assignment: QueryVariableAssignment,
) -> Dict[str, QuantifiedVariableAssignment]:
    """
    Reconstructs the values of the user variables of a query set.

    :param variables: the variables of the query set.
    :param query_variable_mapping: the variable that each query variable
        represents, from the plan of the query.
    :param steps: the compilation steps of the query followed by those of its
        partition.
    :param query_assignment: the values that the solver assigned to the query
        variables.
    :returns: the user variables, keyed by their names, in the order in which
        they are bound.
    :raises ReconstructionError: if the values cannot be reconstructed.
    """
    unknown = query_assignment.keys() - query_variable_mapping.keys()
    if unknown:
        raise ReconstructionError(
            "the solver returned values for the unknown variables "
            + ", ".join(sorted(unknown))
        )
    assignment: _Assignment = {
        query_variable_mapping[name]: _scalar(value)
        for name, value in query_assignment.items()
    }
    for step in steps:
        _apply_step(assignment, step)

    result: Dict[str, QuantifiedVariableAssignment] = {}
    for variable, info in variables.ordered_user_variables():
        name = variables.variable_name(variable)
        if variable not in assignment:
            raise ReconstructionError(
                f"the compilation steps do not give a value for the variable {name}"
            )
        value = _user_variable_value(name, info.userVariableRep, assignment[variable])
        result[name] = QuantifiedVariableAssignment(info.userVariableType, value)
    return result
