type InputVector = Tensor Real [50]
type OutputVector = Tensor Real [1]
type NormalisedInputVector = Tensor Real [50]

type Label = Index 2

malicious = 1
benign = 0

maxValues : InputVector
maxValues =
  [742375299,
   71891,
   142246,
   52230856,
   196028307,
     4380,
     1460,
     1398,
    18980,
     2920,
     4305,
    693139418,
    427628329,
    608186719,
    608186719,
    742321552,
    428536994,
    742272415,
    607777412,
        1,
        0,
        0,
        0,
    1439748,
    2844928,
        2,
       24,
       68,
    18829,
    214136,
        0,
        2,
        2,
       28,
     2470,
     4439,
        0,
        0,
        0,
    113001890,
    77399,
    30432989,
        1,
     1455,
        0,
     1205,
    65535,
    65535,
    37896,
       44]

minValues : InputVector
minValues =
  [
  0,
  1,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0,
  0
  ]

normalise : InputVector -> NormalisedInputVector
normalise x = foreach i .
  let maxValue = maxValues ! i in
  let minValue = minValues ! i in
  if maxValue == minValue
    then x ! i
    else (x ! i - minValue) / (maxValue - minValue)

-------------
-- Network --
-------------

network classify:
  input x:
    type = NormalisedInputVector
  output y:
    type = OutputVector

-------------
-- Dataset --
-------------

-- This could also be an inferable parameter
datasetSize : Nat
datasetSize = 8

dataset inputDataset:
  type = Vector InputVector datasetSize

property isSane:
  type = Bool
  definition = classify (normalise (inputDataset ! 0)) ! 0 <= 10
