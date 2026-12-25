network f:
  input x:
    type = Tensor Real [2, 3]
  output y:
    type = Tensor Real [2, 3]

input : Tensor Real [2, 3]
input = [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]]

double : Real -> Real
double v = 2 * v

-- A map over a tensor of rank two.
property rank2:
  type = Bool
  definition = forall i j . mapTensor double (f input) ! i ! j >= 0

-- A map over a tensor of rank zero.
property rank0:
  type = Bool
  definition = mapTensor double (f input ! 1 ! 2) >= 0

-- A map whose result is a tensor of Booleans.
property boolean:
  type = Bool
  definition = forall i j . mapTensor (\v -> v >= 0) (f input) ! i ! j
