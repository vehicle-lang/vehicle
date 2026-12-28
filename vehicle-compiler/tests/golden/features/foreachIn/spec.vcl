-- Tests `foreach ... in ...` and properties that are lists of booleans.
dataset testData:
  type = List (Tensor Real [2])

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

points : List (Tensor Real [2])
points = [[0, 1], [1, 2]]

correct : Tensor Real [2] -> Bool
correct image = forall j . f image ! 0 >= f image ! j

scoresPositive : Tensor Real [2] -> Vector Bool 3
scoresPositive x = foreach j . f x ! j >= 0

robustAround : Tensor Real [2] -> Bool
robustAround p = forall (x : Tensor Real [2]) .
  (forall j . p ! j - 0.125 <= x ! j <= p ! j + 0.125) => f x ! 0 >= 0

allRobust : List (Tensor Real [2]) -> List Bool
allRobust ps = foreach p in ps . robustAround p

property overDataset:
  type = List Bool
  definition = foreach image in testData . correct image

property overLiteral:
  type = List Bool
  definition = foreach p in points . robustAround p

property inferredType:
  definition = foreach p in points . robustAround p

property literal:
  type = List Bool
  definition = [robustAround [0, 0], f [0, 0] ! 1 >= 0]

property nested:
  type = List (List Bool)
  definition = foreach p in points . foreach q in [[0, 0], p] . f p ! 0 <= f q ! 1

property jagged:
  type = List (List Bool)
  definition = [[f [0, 0] ! 0 >= 0], [f [0, 1] ! 0 >= 0, f [1, 0] ! 0 >= 0]]

property listOfVectors:
  type = List (Vector Bool 3)
  definition = foreach p in points . foreach j . f p ! j >= 0

property listOfVectorsFromFunction:
  type = List (Vector Bool 3)
  definition = foreach p in points . scoresPositive p

property listOfTensors:
  type = List (Tensor Bool [2, 3])
  definition = foreach p in points . foreach i j . f p ! j >= p ! i

property vectorOfLists:
  type = Vector (List Bool) 3
  definition = foreach j . foreach p in points . f p ! j >= 0

property fromFunction:
  type = List Bool
  definition = allRobust points
