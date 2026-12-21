from __future__ import annotations

import ast as py
from dataclasses import dataclass
from typing import TYPE_CHECKING, Any, Callable, Sequence, cast

from typing_extensions import override

from ...common._utils import require_optional_dependency

if TYPE_CHECKING:
    import torch
else:  # pragma: no cover - exercised implicitly
    torch = require_optional_dependency(
        "torch",
        extra="pytorch",
        feature="The PyTorch loss backend",
    )

from ...common.compiler._haskell.program import ComparisonOp, TensorElementType
from ...common.compiler.error import VehicleInternalError
from ..abstract import PythonTranslation
from ..abstract._builtins import ABCBuiltins

################################################################################
### Type-safe PyTorch wrappers
################################################################################


def _torch_tensor(*args: Any, **kwargs: Any) -> torch.Tensor:
    """Type-safe wrapper for torch.tensor that casts complex return type to torch.Tensor."""
    return cast(torch.Tensor, torch.tensor(*args, **kwargs))


def _comparison(op: ComparisonOp, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
    match op:
        case "Eq":
            return torch.eq(x, y)
        case "Ne":
            return torch.ne(x, y)
        case "Le":
            return torch.le(x, y)
        case "Lt":
            return torch.lt(x, y)
        case "Ge":
            return torch.ge(x, y)
        case "Gt":
            return torch.gt(x, y)
        case _:
            raise VehicleInternalError(f"Unknown comparison operation: {op}")


################################################################################
### Interpretations of Vehicle builtins in PyTorch
################################################################################


@dataclass(frozen=True)
class PyTorchBuiltins(
    ABCBuiltins[
        float,
        torch.Tensor,
    ]
):
    dtype_index: torch.dtype = torch.int32
    dtype_rat: torch.dtype = torch.float32

    @override
    def BoolNot(self, x: torch.Tensor) -> torch.Tensor:
        return torch.logical_not(x)

    @override
    def BoolAnd(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.logical_and(x, y)

    @override
    def BoolOr(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.logical_or(x, y)

    @override
    def BoolImplies(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.logical_or(torch.logical_not(x), y)

    @override
    def BoolCompareIndex(self, op: ComparisonOp, x: int, y: int) -> torch.Tensor:
        tx = _torch_tensor(data=x, dtype=self.dtype_index)
        ty = _torch_tensor(data=y, dtype=self.dtype_index)
        return _comparison(op, tx, ty)

    @override
    def BoolCompareNat(self, op: ComparisonOp, x: int, y: int) -> torch.Tensor:
        tx = _torch_tensor(data=x, dtype=self.dtype_index)
        ty = _torch_tensor(data=y, dtype=self.dtype_index)
        return _comparison(op, tx, ty)

    @override
    def BoolCompareRatTensor(
        self,
        op: ComparisonOp,
        pointwise_dims: Sequence[int],
        reduce_dims: Sequence[int],
        x: torch.Tensor,
        y: torch.Tensor,
    ) -> torch.Tensor:
        _ = pointwise_dims
        result = _comparison(op, torch.as_tensor(x), torch.as_tensor(y))
        for _ in reduce_dims:
            result = torch.all(result, dim=-1)
        return result

    @override
    def BoolReduceAnd(self, x: torch.Tensor) -> torch.Tensor:
        return torch.all(x)

    @override
    def BoolReduceOr(self, x: torch.Tensor) -> torch.Tensor:
        return torch.any(x)

    @override
    def BoolIf(self, c: Any, x: Any, y: Any) -> Any:
        # A condition that is a plain Python bool (e.g. a `Bool` parameter)
        # simply selects a branch.
        if isinstance(c, bool):
            return x if c else y

        if isinstance(x, torch.Tensor) and isinstance(y, torch.Tensor):
            return torch.where(c, x, y)

        # Otherwise the branches are records (dicts), vectors (lists) or nestings
        # of them, which have the same structure as they have the same type, so
        # select between each pair of corresponding elements.
        def select(x_elem: Any, y_elem: Any) -> Any:
            if isinstance(x_elem, torch.Tensor) and isinstance(y_elem, torch.Tensor):
                return torch.where(c, x_elem, y_elem)
            # Non-tensor elements (e.g. indices) cannot be selected between
            # symbolically, so this requires the condition to be concrete.
            return x_elem if bool(c) else y_elem

        from torch.utils._pytree import tree_map

        return tree_map(select, x, y)

    @override
    def NegRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.neg(torch.as_tensor(x))

    @override
    def AddRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.add(x, y)

    @override
    def SubRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.sub(x, y)

    @override
    def MulRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.mul(x, y)

    @override
    def DivRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.div(x, y)

    @override
    def MinRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.minimum(torch.as_tensor(x), torch.as_tensor(y))

    @override
    def MaxRatTensor(self, x: torch.Tensor, y: torch.Tensor) -> torch.Tensor:
        return torch.maximum(torch.as_tensor(x), torch.as_tensor(y))

    @override
    def PowRatTensor(self, x: torch.Tensor, y: float) -> torch.Tensor:
        return torch.pow(torch.as_tensor(x), torch.as_tensor(y))

    @override
    def LogRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.log(torch.as_tensor(x))

    @override
    def ExpRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.exp(torch.as_tensor(x))

    @override
    def ReduceAddRatTensor(self, xs: torch.Tensor) -> torch.Tensor:
        return torch.sum(xs)

    @override
    def ReduceMulRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.prod(x)

    @override
    def ReduceMinRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.min(x)

    @override
    def ReduceMaxRatTensor(self, x: torch.Tensor) -> torch.Tensor:
        return torch.max(x)

    @override
    def WhereTensor(
        self, input: torch.Tensor, condition: torch.Tensor, false_value: torch.Tensor
    ) -> torch.Tensor:
        return torch.where(condition=condition, input=input, other=false_value)

    def _dtype(self, element_type: TensorElementType) -> torch.dtype:
        match element_type:
            case "BoolElementType":
                return torch.bool
            case "RatElementType":
                return self.dtype_rat
            case "IndexElementType":
                return torch.int64

    def _scalar(
        self, element_type: TensorElementType, value: Any
    ) -> bool | float | int:
        # Rationals in literals are given as fractions, which torch cannot convert.
        match element_type:
            case "BoolElementType":
                return bool(value)
            case "RatElementType":
                return float(value)
            case "IndexElementType":
                return int(value)

    @override
    def ConstTensor(
        self,
        element_type: TensorElementType,
        value: torch.Tensor | float | bool,
        shape: Sequence[int],
    ) -> torch.Tensor:
        return torch.full(
            size=shape,
            fill_value=self._scalar(element_type, value),
            dtype=self._dtype(element_type),
        )

    @override
    def DenseTensor(
        self,
        element_type: TensorElementType,
        values: Sequence[float | bool],
        shape: Sequence[int],
    ) -> torch.Tensor:
        return _torch_tensor(
            data=[self._scalar(element_type, value) for value in values],
            dtype=self._dtype(element_type),
        ).reshape(shape)

    @override
    def Transpose(self, xs: torch.Tensor) -> torch.Tensor:
        # Note: torch.transpose only works for 2D tensors, so we use permute for generality
        return xs.permute(*reversed(range(xs.ndim)))

    @override
    def StackTensor(
        self, element_type: TensorElementType, tensors: Sequence[torch.Tensor]
    ) -> torch.Tensor:
        # The elements may be Python scalars, e.g. the values of parameters.
        dtype = self._dtype(element_type)
        return torch.stack([torch.as_tensor(x, dtype=dtype) for x in tensors])

    @override
    def AtTensor(
        self, xs: torch.Tensor | tuple[torch.Tensor, ...] | list[torch.Tensor], i: int
    ) -> torch.Tensor:
        return xs[i]

    @override
    def ForeachTensor(
        self, size: int, function: Callable[[int], torch.Tensor]
    ) -> torch.Tensor:
        # Apply the function to each index and stack the results
        return torch.stack([function(i) for i in range(size)])

    @override
    def MapTensor(
        self, function: Callable[[torch.Tensor], torch.Tensor], xs: torch.Tensor
    ) -> torch.Tensor:
        # Map over the outermost dimension, as `ForeachTensor` does, until the
        # elements are scalars.
        xs = torch.as_tensor(xs)
        if xs.ndim == 0:
            return function(xs)
        return torch.stack([self.MapTensor(function, x) for x in xs])


################################################################################
### PyTorch Translation
################################################################################


@dataclass(frozen=True, init=False)
class PyTorchTranslation(PythonTranslation):
    def __init__(self) -> None:
        super().__init__(
            builtins=PyTorchBuiltins(),
            module_header=[
                py.Import(
                    names=[
                        py.alias(
                            name="torch",
                            asname=None,
                            lineno=0,
                            col_offset=0,
                        )
                    ],
                    lineno=0,
                    col_offset=0,
                )
            ],
        )
