-- Tests declaring the number of batch dimensions in the files of networks.

@parameter(infer=True)
inputSize : Nat

@parameter(infer=True)
outputSize : Nat

-- The shapes in the file are [batch_size, 3] and [batch_size, 6].
@network(batchDims=1)
f : Tensor Real [inputSize] -> Tensor Real [outputSize]

-- The shapes in the file are [1, 1, 3] and [1, 2, 2]. The dimension of size 1
-- that is not a batch dimension can be added when the network is applied.
@network(batchDims=1)
g : Tensor Real [1, 3] -> Tensor Real [2, 2]

@property
p : Bool
p = forall x . (forall i . 0 <= x ! i <= 1) => reduceAdd (f x) <= 1

@property
q : Bool
q = forall x . (forall i . 0 <= x ! i <= 1) => g [x] ! 1 ! 0 <= 1
