-- Tests the status of each resource output by `vehicle list`, when the values
-- of some resources are not provided or are invalid.

-- Inferred from the dataset 'd'.
parameter n:
  type = Nat
  inferable = True

-- Cannot be inferred, as it is not used as the dimension of any dataset.
parameter m:
  type = Nat
  inferable = True

-- Provided. The file itself is not checked, and its size cannot yet be
-- determined as the value of 'm' is not known.
network f:
  input x:
    type = Tensor Real [m]
  output y:
    type = Tensor Real [1]

-- Provided with a valid value. Note that it is declared before the dataset
-- 'd' from which the value of its size 'n' is inferred.
parameter label:
  type = Index n

-- Provided with a value that is too large for its size 'n'.
parameter badLabel:
  type = Index n

-- Provided, but as the value of its size 'm' cannot be inferred only the
-- format of its value can be checked.
parameter otherLabel:
  type = Index m

-- Provided with a valid value.
dataset d:
  type = Vector Nat n

-- Provided with a dataset of the wrong size.
dataset e:
  type = Vector Nat 5

-- Provided with a value that cannot be parsed.
parameter epsilon:
  type = Real

-- Not provided.
parameter flag:
  type = Bool

-- Provided with a valid value.
parameter k:
  type = Nat
