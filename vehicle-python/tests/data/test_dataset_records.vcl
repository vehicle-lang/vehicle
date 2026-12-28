-- A dataset of records whose fields have different types.
record Example:
  point : Tensor Real [2]
  label : Index 4

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [4]

parameter n:
  type = Nat
  inferable = True

dataset examples:
  type = Vector Example n

property correct:
  type = Vector Bool n
  definition = foreach i . f (examples ! i).point ! (examples ! i).label >= 0
