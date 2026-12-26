network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

points : List (Tensor Real [2])
points = [[0, 1], [1, 1]]

property forallIn:
  type = Bool
  definition = forall e in points . f e ! 0 >= 0

property existsIn:
  type = Bool
  definition = exists e in points . f e ! 0 >= 0

property forallInAroundPoint:
  type = Bool
  definition = forall e in points . forall x . (forall j . e ! j - 1 <= x ! j <= e ! j + 1) => f x ! 0 >= f e ! 0

-- The elements of the list have no gradients.
property forallInWithoutNetwork:
  type = Bool
  definition = (forall e in points . e ! 0 >= 0) and f [0, 0] ! 0 >= 0

allAbove : List (Tensor Real [2]) -> Bool
allAbove xs = forall x . (forall j . 0 <= x ! j <= 1) => (forall e in xs . f x ! 0 >= e ! 0)

property forallInParameter:
  type = Bool
  definition = allAbove points
