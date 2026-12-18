from abc import ABCMeta, abstractmethod
from dataclasses import dataclass
from typing import Any, Callable, Generic, Sequence, final

from typing_extensions import TypeAlias, TypeVar

from ...common.compiler._haskell import program

################################################################################
# Runtime Interface Types (Matching Vehicle Type System)
################################################################################
#
# These type variables define the abstract runtime interface that matches the
# Vehicle type system. The Vehicle type system has:
#   - Scalar types: Rat, Index
#   - Tensor type: Tensor a (generic over element type)
#
# Backends provide concrete implementations, e.g. for TensorFlow: Tensor → tf.Tensor
#
################################################################################

# Scalar types (Vehicle's base types)
Index = TypeVar("Index")  # Vehicle Index → backend scalar
Rat = TypeVar("Rat")  # Vehicle Rat → backend scalar
Vector = TypeVar("Vector")  # Vehicle Vector a → backend vector

# Generic tensor type (Vehicle's Tensor a - polymorphic over element type)
Tensor = TypeVar("Tensor")  # Vehicle Tensor a → backend tensor


@dataclass(frozen=True, init=False)
class ABCBuiltins(
    Generic[
        Index,
        Rat,
        Tensor,
        Vector,
    ],
    metaclass=ABCMeta,
):
    @abstractmethod
    def BoolTensor(self, x: program.Tensor[bool]) -> Tensor: ...

    @abstractmethod
    def BoolNot(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolAnd(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolOr(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolImplies(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolCompareIndex(self, op: str, x: Index, y: Index) -> Tensor: ...

    @abstractmethod
    def BoolCompareNat(self, op: str, x: Index, y: Index) -> Tensor: ...

    @abstractmethod
    def BoolCompareRatTensor(
        self,
        op: str,
        pointwise_dims: Sequence[Index],
        reduce_dims: Sequence[Index],
        x: Tensor,
        y: Tensor,
    ) -> Tensor: ...

    @abstractmethod
    def BoolReduceAnd(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolReduceOr(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def BoolIf(self, c: Tensor, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def RatTensor(self, x: program.Tensor[program.ExtendedFraction]) -> Tensor: ...

    @abstractmethod
    def NegRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def AddRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def SubRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def MulRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def DivRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def MinRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def MaxRatTensor(self, x: Tensor, y: Tensor) -> Tensor: ...

    @abstractmethod
    def PowRatTensor(self, x: Tensor, y: Rat) -> Tensor: ...

    @abstractmethod
    def LogRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def ExpRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def ReduceAddRatTensor(self, xs: Tensor) -> Tensor: ...

    @abstractmethod
    def ReduceMulRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def ReduceMinRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def ReduceMaxRatTensor(self, x: Tensor) -> Tensor: ...

    @abstractmethod
    def WhereTensor(
        self, input: Tensor, condition: Tensor, false_value: Tensor
    ) -> Tensor: ...

    @abstractmethod
    def Transpose(self, xs: Tensor) -> Tensor: ...

    @abstractmethod
    def StackTensor(self, tensors: Sequence[Tensor]) -> Tensor: ...

    @abstractmethod
    def ConstTensor(self, value: Rat, shape: Sequence[Index]) -> Tensor: ...

    @abstractmethod
    def AtTensor(self, xs: Tensor, i: Index) -> Tensor: ...

    @abstractmethod
    def ForeachTensor(self, size: int, function: Callable[[int], Tensor]) -> Tensor: ...

    @abstractmethod
    def VectorLiteral(self, xs: Sequence[Any]) -> Vector: ...

    @abstractmethod
    def AtVector(self, xs: Vector, i: Index) -> Any: ...

    @abstractmethod
    def ForeachVector(self, size: int, function: Callable[[int], Any]) -> Vector: ...

    @abstractmethod
    def DenseTensor(self, values: Sequence[Rat], shape: Sequence[Index]) -> Tensor: ...

    # Lists are represented as Python tuples, whatever the training framework,
    # so their operations are shared by every backend. Functions passed to them
    # are curried, as Vehicle lambdas are translated to one-argument lambdas.

    @final
    def ListNil(self) -> tuple[Any, ...]:
        return ()

    @final
    def ListCons(self, x: Any, xs: tuple[Any, ...]) -> tuple[Any, ...]:
        return (x, *xs)

    @final
    def FoldList(
        self,
        function: Callable[[Any], Callable[[Any], Any]],
        initial: Any,
        xs: tuple[Any, ...],
    ) -> Any:
        result = initial
        for x in reversed(xs):
            result = function(x)(result)
        return result

    @final
    def MapList(
        self, function: Callable[[Any], Any], xs: tuple[Any, ...]
    ) -> tuple[Any, ...]:
        return tuple(function(x) for x in xs)

    @final
    def ReverseList(self, xs: tuple[Any, ...]) -> tuple[Any, ...]:
        return tuple(reversed(xs))

    @final
    def AppendList(self, xs: tuple[Any, ...], ys: tuple[Any, ...]) -> tuple[Any, ...]:
        return (*xs, *ys)


AnyBuiltins: TypeAlias = ABCBuiltins[Any, Any, Any, Any]
