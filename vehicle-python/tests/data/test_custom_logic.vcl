-- A user-defined logic is used even when it is not one of the requested
-- declarations.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

differentiableLogic CustomLoss:
  trueElement                = 0
  falseElement               = infinity
  pointwiseNegation          = \{dims} x -> (const 1 dims) / x
  pointwiseConjunction       = \x y -> x + y
  pointwiseDisjunction       = \x y -> x * y
  pointwiseLessThan          = \{dims} x y -> max (const 0 dims) (x - y)
  pointwiseLessEqualThan     = \{dims} x y -> max (const 0 dims) (x - y)
  pointwiseGreaterThan       = \{dims} x y -> max (const 0 dims) (y - x)
  pointwiseGreaterEqualThan  = \{dims} x y -> max (const 0 dims) (y - x)
  pointwiseEqual             = \x y -> max (x - y) (y - x)
  pointwiseNotEqual          = \{dims} x y -> (const 1 dims) / max (x - y) (y - x)
  reduceConjunction          = \xs -> reduceAdd xs
  reduceDisjunction          = \xs -> reduceMul xs

property p:
  type = Bool
  definition = forall x . f x ! 0 >= 0

property q:
  type = Bool
  definition = forall x . f x ! 0 <= 1
