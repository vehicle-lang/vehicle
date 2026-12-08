-- A multi-modal network, i.e. one whose input and output types are records
-- with multiple fields. Each field corresponds to a separate input (or
-- output) of the network, in the order in which the fields are declared.

@tensor
record Pair where
  { p1 : Real
  , p2 : Real
  }

record Input where
  { image : Tensor Real [2]
  , meta  : Pair
  }

record Output where
  { score : Real
  , aux   : Tensor Real [2]
  }

@network
f : Input -> Output

validInput : Input -> Bool
validInput x =
  (forall i . 0 <= x.image ! i <= 1) and
  0 <= x.meta.p1 <= 1 and
  0 <= x.meta.p2 <= 1

@property
scorePositive : Bool
scorePositive = forall x . validInput x => (f x).score >= 0

-- The network is only applied once as both applications are to `x`.
@property
outputsBounded : Bool
outputsBounded = forall x . validInput x => (f x).score <= 10 and (f x).aux ! 1 <= 2

-- The network is applied twice, to `x` and `y`.
@property
monotonic : Bool
monotonic = forall x y .
  validInput x and validInput y and x.image ! 0 <= y.image ! 0 =>
    (f x).score <= (f y).score
