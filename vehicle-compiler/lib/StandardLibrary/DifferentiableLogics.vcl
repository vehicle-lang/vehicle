import StandardLibrary.Core
import StandardLibrary.Resources

{-
record DifferentiableElementLogic where
  { true             : Real
  , false            : Real
  , negation         : Real -> Real
  , conjunction      : Real -> Real -> Real
  , disjunction      : Real -> Real -> Real
  , lessThan         : Real -> Real -> Real
  , lessEqualThan    : Real -> Real -> Real
  , greaterThan      : Real -> Real -> Real
  , greaterEqualThan : Real -> Real -> Real
  , equal            : Real -> Real -> Real
  , notEqual         : Real -> Real -> Real
  }
-}

record DifferentiableTensorLogic where
  { trueElement               : Real
  , falseElement              : Real
  , pointwiseNegation         : Tensor Real dims -> Tensor Real dims
  , pointwiseConjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseDisjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseLessThan         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseLessEqualThan    : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseGreaterThan      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseGreaterEqualThan : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseEqual            : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseNotEqual         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , reduceConjunction         : Tensor Real dims -> Real
  , reduceDisjunction         : Tensor Real dims -> Real
  }

VehicleLoss : DifferentiableTensorLogic
VehicleLoss =
  { trueElement                = -infinity
  , falseElement               = infinity
  , pointwiseNegation          = \x -> -x
  , pointwiseConjunction       = \x y -> max x y
  , pointwiseDisjunction       = \x y -> min x y
  , pointwiseLessThan          = \x y -> x - y
  , pointwiseLessEqualThan     = \x y -> x - y
  , pointwiseGreaterThan       = \x y -> y - x
  , pointwiseGreaterEqualThan  = \x y -> y - x
  , pointwiseEqual             = \x y -> min (x - y) (y - x)
  , pointwiseNotEqual          = \x y -> max (x - y) (y - x)
  , reduceConjunction          = \xs -> reduceMax xs
  , reduceDisjunction          = \xs -> reduceMin xs
  }

DL2Loss : DifferentiableTensorLogic
DL2Loss =
  { trueElement                = 0
  , falseElement               = infinity
  , pointwiseNegation          = \{dims} x -> (const 1 dims) / x
  , pointwiseConjunction       = \x y -> x + y
  , pointwiseDisjunction       = \x y -> x * y
  , pointwiseLessThan          = \{dims} x y -> max (const 0 dims) (x - y)
  , pointwiseLessEqualThan     = \{dims} x y -> max (const 0 dims) (x - y)
  , pointwiseGreaterThan       = \{dims} x y -> max (const 0 dims) (y - x)
  , pointwiseGreaterEqualThan  = \{dims} x y -> max (const 0 dims) (y - x)
  , pointwiseEqual             = \x y -> max (x - y) (y - x)
  , pointwiseNotEqual          = \{dims} x y -> (const 1 dims) / max (x - y) (y - x)
  , reduceConjunction          = \xs -> reduceAdd xs
  , reduceDisjunction          = \xs -> reduceMul xs
  }

-- | The temperature of the `QLLAdditive` logic. The larger its value, the more
-- closely the logic's conjunction and disjunction approximate `max` and `min`.
@parameter
qllTemperature : Real

QLLAdditive : DifferentiableTensorLogic
QLLAdditive =
  { trueElement                = -infinity
  , falseElement               = infinity
  , pointwiseNegation          = \x -> -x
  , pointwiseConjunction       = \{dims} x y -> (const (1 / qllTemperature) dims) * log (exp (const qllTemperature dims * x) + exp (const qllTemperature dims * y))
  , pointwiseDisjunction       = \{dims} x y -> -(const (1 / qllTemperature) dims) * log (exp (const (-qllTemperature) dims * x) + exp (const (-qllTemperature) dims * y))
  , pointwiseLessThan          = \x y -> x - y
  , pointwiseLessEqualThan     = \x y -> x - y
  , pointwiseGreaterThan       = \x y -> y - x
  , pointwiseGreaterEqualThan  = \x y -> y - x
  , pointwiseEqual             = \x y -> max (x - y) (y - x)
  , pointwiseNotEqual          = \x y -> - max (x - y) (y - x)
  , reduceConjunction          = \{dims} xs -> (1 / qllTemperature) * log (reduceAdd (exp (const qllTemperature dims * xs)))
  , reduceDisjunction          = \{dims} xs -> -(1 / qllTemperature) * log (reduceAdd (exp (const (-qllTemperature) dims * xs)))
  }
