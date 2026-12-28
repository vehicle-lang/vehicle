network f:
  input x:
    type = Tensor Real [1, 2]
  output y:
    type = Tensor Real [1, 2]

dataset points:
  type = List (Tensor Real [1, 2])

property foreachIn:
  type = List Bool
  definition = foreach e in points . f e ! 0 ! 0 >= 3

property nested:
  type = List (List Bool)
  definition = foreach e in points . foreach x in [2, 3] . f e ! 0 ! 0 >= x

property unrolled:
  type = Vector Bool 2
  definition = [f [[0, 1]] ! 0 ! 0 >= 3, f [[1, 2]] ! 0 ! 0 >= 3]
