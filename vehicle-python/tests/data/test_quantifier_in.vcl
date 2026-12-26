network f:
  input x:
    type = Tensor Real [1, 2]
  output y:
    type = Tensor Real [1, 2]

points : List (Tensor Real [1, 2])
points = [[[0, 1]], [[1, 2]]]

property forallIn:
  type = Bool
  definition = forall e in points . f e ! 0 ! 0 >= 3

property forallUnrolled:
  type = Bool
  definition = f [[0, 1]] ! 0 ! 0 >= 3 and f [[1, 2]] ! 0 ! 0 >= 3

property existsIn:
  type = Bool
  definition = exists e in points . f e ! 0 ! 0 >= 3

property existsUnrolled:
  type = Bool
  definition = f [[0, 1]] ! 0 ! 0 >= 3 or f [[1, 2]] ! 0 ! 0 >= 3
