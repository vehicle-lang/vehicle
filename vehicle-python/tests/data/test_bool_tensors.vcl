parameter strict:
  type = Bool

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

constMask : Tensor Bool [2]
constMask = const strict [2]

literalMask : Tensor Bool [2]
literalMask = [True, False]

property constant:
  type = Bool
  definition = forall (x : Tensor Real [2]) . 0.0 <= x ! 0 <= 1.0 => (forall (i : Index 2) . constMask ! i or f x ! i >= 0.5)

property literal:
  type = Bool
  definition = forall (x : Tensor Real [2]) . 0.0 <= x ! 0 <= 1.0 => (forall (i : Index 2) . literalMask ! i or f x ! i >= 0.5)
