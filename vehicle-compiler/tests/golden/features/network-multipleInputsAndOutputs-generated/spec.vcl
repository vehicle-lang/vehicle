-- A network with several inputs and outputs, for which the types `f'Input` and
-- `f'Output` are generated.

tensor record Metadata:
  brightness : Real
  contrast   : Real

network f:
  input image:
    type = Tensor Real [2]
  input meta:
    type = Metadata
  output score:
    type = Real
  output labels:
    type = Tensor Real [3]

validInput : f'Input -> Bool
validInput x =
  (forall i . 0 <= x.image ! i <= 1) and
  0 <= x.meta.brightness <= 1 and
  0 <= x.meta.contrast <= 1

positive : f'Output -> Bool
positive y = y.score >= 0

property scorePositive:
  type = Bool
  definition = forall x . validInput x => positive (f x)

property labelsBounded:
  type = Bool
  definition = forall (x : f'Input) . validInput x => (f x).labels ! 0 <= 10
