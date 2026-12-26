network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

dataset : List (Tensor Real [2])
dataset = [[0.5,1.0]]

property empty:
  type = Bool
  definition = forall x in dataset . True

property double:
  type = Bool
  definition = forall x in dataset . forall y in dataset . x == y

property forallForallIn:
  type = Bool
  definition = forall x . forall y in dataset . x == y

property forallInForall:
  type = Bool
  definition = forall x in dataset . forall y . f x != y
