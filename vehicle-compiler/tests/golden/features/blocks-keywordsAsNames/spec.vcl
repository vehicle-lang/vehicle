-- The keywords of blocks can also be used as names.

network network:
  input input:
    type = Tensor Real [2]
  output output:
    type = Tensor Real [2]

dataset : Tensor Real [2]
dataset = [0, 1]

record tensor:
  input  : Real
  output : Real

tensorValue : tensor
tensorValue = { input = 0, output = 1 }

parameter : Real -> Real -> Real
parameter recordValue logic =
  recordValue + logic

typeclass x = x

property property:
  type = Bool
  definition = forall differentiableLogic . network differentiableLogic ! 0 >= tensorValue.input

property logic:
  type = Bool
  definition = parameter 0 1 >= typeclass (dataset ! 0)
