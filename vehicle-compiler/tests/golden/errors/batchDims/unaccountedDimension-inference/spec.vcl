-- As the number of batch dimensions is declared, a mismatch is an error in its
-- own right, rather than a reason why the parameter could not be inferred.
@parameter(infer=True)
n : Nat

@network(batchDims=1)
f : Tensor Real [n, 28] -> Tensor Real [1]
