-- Quantification over `Bool`, which is a finite type.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

-- Purely Boolean quantifiers.
property excludedMiddle:
  type = Bool
  definition = forall (b : Bool) . b or not b

property someTrue:
  type = Bool
  definition = exists (b : Bool) . b

-- A quantifier over `Bool` whose body contains a quantifier over an
-- infinite domain.
property eitherBound:
  type = Bool
  definition = forall (b : Bool) . forall x . -1 <= x ! 0 <= 1 =>
    (if b then f x ! 0 >= -10 else f x ! 0 <= 10)

-- A predicate that is not a lambda.
pred : Bool -> Bool
pred b = b or not b

property nonLambda:
  type = Bool
  definition = forall (b : Bool) . pred b
