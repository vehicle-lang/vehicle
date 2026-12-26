-- Functions that contain a quantifier and use the contents of their parameters,
-- whose values are not known when the function is compiled.

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

record Example:
  image : Tensor Real [2]
  weight : Real
  label : Index 3
  active : Bool

validInput : Tensor Real [2] -> Bool
validInput x = forall j . 0 <= x ! j <= 1

--------------------------------------------------------------------------------
-- Records

recordInBody : Example -> Bool
recordInBody e = forall x . validInput x => f x ! e.label >= e.image ! 0 + e.weight

recordInBounds : Example -> Bool
recordInBounds e = forall x . (forall j . e.image ! j - 1 <= x ! j <= e.image ! j + e.weight) => f x ! 0 >= 0

recordInExtrema : Example -> Bool
recordInExtrema e = forall x . validInput x and max (x ! 0) e.weight <= 1 => f x ! 0 >= reduceMax e.image

recordInCondition : Example -> Bool
recordInCondition e = forall x . validInput x and not e.active => (if e.active then f x ! 0 else f x ! 1) >= 0

--------------------------------------------------------------------------------
-- Tensors and vectors

tensorAt : Tensor Real [2] -> Bool
tensorAt xs = forall x . validInput x => f x ! 0 >= xs ! 0

vectorAt : Vector Real 2 -> Bool
vectorAt xs = forall x . validInput x => f x ! 0 >= xs ! 0

indexInto : Index 2 -> Bool
indexInto i = forall x . validInput x and x ! i <= 0.5 => f x ! 0 >= 0

--------------------------------------------------------------------------------
-- Properties

example : Example
example = {image = [0, 1], weight = 0.5, label = 1, active = True}

property records:
  type = Vector Bool 4
  definition = [recordInBody example, recordInBounds example, recordInExtrema example, recordInCondition example]

property tensors:
  type = Vector Bool 3
  definition = [tensorAt [0, 1], vectorAt [0, 1], indexInto 1]
