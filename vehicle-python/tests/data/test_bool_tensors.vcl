@parameter
strict : Bool

@network
f : Tensor Real [2] -> Tensor Real [2]

constMask : Tensor Bool [2]
constMask = const strict [2]

literalMask : Tensor Bool [2]
literalMask = [True, False]

@property
constant : Bool
constant = forall (x : Tensor Real [2]) . 0.0 <= x ! 0 <= 1.0 => (forall (i : Index 2) . constMask ! i or f x ! i >= 0.5)

@property
literal : Bool
literal = forall (x : Tensor Real [2]) . 0.0 <= x ! 0 <= 1.0 => (forall (i : Index 2) . literalMask ! i or f x ! i >= 0.5)
