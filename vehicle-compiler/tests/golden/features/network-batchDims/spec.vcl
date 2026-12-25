-- Tests declaring the number of batch dimensions in the files of networks.

parameter inputSize:
  type = Nat
  inferable = True

parameter outputSize:
  type = Nat
  inferable = True

-- The shapes in the file are [batch_size, 3] and [batch_size, 6].
network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [inputSize]
  output y:
    type = Tensor Real [outputSize]

-- The shapes in the file are [1, 1, 3] and [1, 2, 2]. The dimension of size 1
-- that is not a batch dimension can be added when the network is applied.
network g:
  batchDimensions = 1
  input x:
    type = Tensor Real [1, 3]
  output y:
    type = Tensor Real [2, 2]

property p:
  type = Bool
  definition = forall x . (forall i . 0 <= x ! i <= 1) => reduceAdd (f x) <= 1

property q:
  type = Bool
  definition = forall x . (forall i . 0 <= x ! i <= 1) => g [x] ! 1 ! 0 <= 1
