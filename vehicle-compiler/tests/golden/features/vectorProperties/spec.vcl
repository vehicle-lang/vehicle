-- Tests exporting properties that are vectors and tensors of booleans, which
-- are single propositions in theorem provers, however they are constructed.
network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

points : Tensor Real [2, 2]
points = [[0, 0], [0, 1]]

property vector:
  type = Vector Bool 3
  definition = foreach j . f [0, 0] ! j >= 0

property matrix:
  type = Tensor Bool [2, 3]
  definition = foreach i j . f (points ! i) ! j >= 0

property nested:
  type = Vector (Vector Bool 3) 2
  definition = foreach i . foreach j . f (points ! i) ! j >= 0

property literal:
  type = Vector Bool 2
  definition = [f [0, 0] ! 0 >= 0, f [0, 0] ! 1 >= 0]

positive : Tensor Real [2] -> Vector Bool 3
positive x = foreach j . f x ! j >= 0

robust : Tensor Real [2] -> Vector Bool 3
robust x = foreach j . forall (y : Tensor Real [2]) . y ! 0 <= 1 => f y ! j >= x ! 0

property viaFunction:
  type = Vector Bool 3
  definition = positive [0, 0]

property viaFunctionRobust:
  type = Vector Bool 3
  definition = robust [0, 0]

indexable : Tensor Real [2] -> Vector Bool 3
indexable x = foreach j . forall (y : Tensor Real [2]) . y ! 0 <= 1 => f y ! j >= x ! 0

property indexed:
  type = Bool
  definition = indexable [0, 0] ! 0

property nestedFunction:
  type = Vector (Vector Bool 3) 2
  definition = foreach i . positive (points ! i)

property mixed:
  type = Vector Bool 2
  definition = [f [0, 0] ! 0 >= 0, forall (y : Tensor Real [2]) . y ! 0 <= 1 => f y ! 1 >= 0]

property nestedLiteral:
  type = Vector (Vector Bool 2) 2
  definition = [[f [0, 0] ! 0 >= 0, f [0, 0] ! 1 >= 0], [f [0, 1] ! 0 >= 0, f [0, 1] ! 1 >= 0]]
