--------------------------------------------------------------------------------
-- Inputs

inputSize = 30

type InputVector = Tensor Real [inputSize]

--------------------------------------------------------------------------------
-- Outputs

type OutputVector = Tensor Real [2]

type Label = Index 2

pos : Label
pos = 0

neg : Label
neg = 1
--------------------------------------------------------------------------------
-- Network

network classifier:
  input x:
    type = InputVector
  output y:
    type = OutputVector

advises : InputVector -> Label -> Bool
advises x i = forall j . j != i => classifier x ! i > classifier x ! j

--------------------------------------------------------------------------------
-- Dataset
parameter n:
  type = Nat
  inferable = True

dataset inputs:
  type = Tensor Real [n, inputSize]

minList : Tensor Real [n] -> Real
minList v = reduceMin v

maxList : Tensor Real [n] -> Real
maxList v = reduceMax v

inputTranspose : Tensor Real [inputSize, n]
inputTranspose = foreach i . foreach j . inputs ! j ! i

vectorMin : InputVector
vectorMin = foreach i . minList (inputTranspose ! i)

vectorMax :  InputVector
vectorMax = foreach i . maxList (inputTranspose ! i)

hyperRectangle : InputVector -> Bool
hyperRectangle x = forall i . vectorMin ! i  <= x ! i <= vectorMax ! i

property property:
  type = Bool
  definition = forall x . hyperRectangle x => advises x pos
