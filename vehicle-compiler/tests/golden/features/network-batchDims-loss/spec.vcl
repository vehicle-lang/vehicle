-- Tests that networks are called with their batch dimensions by loss functions.

type Input = Tensor Real [2]

@tensor
record Output where
  { low  : Real
  , high : Real
  }

@network(batchDims=1)
f : Input -> Output

@network(batchDims=2)
g : Input -> Tensor Real [1]

@network(batchDims=0)
h : Input -> Tensor Real [1]

@network
k : Input -> Tensor Real [1]

apply : (Input -> Tensor Real [1]) -> Input -> Real
apply network x = network x ! 0

@property
applied : Bool
applied = forall (x : Input) . (forall i . 0 <= x ! i <= 1) =>
  (f x).low <= g x ! 0 and h x ! 0 <= k x ! 0

-- The network is an argument rather than being applied.
@property
unapplied : Bool
unapplied = forall (x : Input) . (forall i . 0 <= x ! i <= 1) => apply g x <= 1
