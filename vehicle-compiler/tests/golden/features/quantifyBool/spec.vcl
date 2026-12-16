-- Quantification over `Bool`, which is a finite type.

@network
f : Tensor Real [1] -> Tensor Real [1]

-- Purely Boolean quantifiers.
@property
excludedMiddle : Bool
excludedMiddle = forall (b : Bool) . b or not b

@property
someTrue : Bool
someTrue = exists (b : Bool) . b

-- A quantifier over `Bool` whose body contains a quantifier over an
-- infinite domain.
@property
eitherBound : Bool
eitherBound = forall (b : Bool) . forall x . -1 <= x ! 0 <= 1 =>
  (if b then f x ! 0 >= -10 else f x ! 0 <= 10)

-- A predicate that is not a lambda.
pred : Bool -> Bool
pred b = b or not b

@property
nonLambda : Bool
nonLambda = forall (b : Bool) . pred b
