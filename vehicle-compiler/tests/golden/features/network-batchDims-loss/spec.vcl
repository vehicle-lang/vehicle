-- Tests that networks are called with their batch dimensions by loss functions.

type Input = Tensor Real [2]

tensor record Output:
  low  : Real
  high : Real

network f:
  batchDimensions = 1
  input x:
    type = Input
  output y:
    type = Output

network g:
  batchDimensions = 2
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

network h:
  batchDimensions = 0
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

network k:
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

apply : (Input -> Tensor Real [1]) -> Input -> Real
apply network x = network x ! 0

property applied:
  type = Bool
  definition = forall (x : Input) . (forall i . 0 <= x ! i <= 1) =>
    (f x).low <= g x ! 0 and h x ! 0 <= k x ! 0

-- The network is an argument rather than being applied.
property unapplied:
  type = Bool
  definition = forall (x : Input) . (forall i . 0 <= x ! i <= 1) => apply g x <= 1
