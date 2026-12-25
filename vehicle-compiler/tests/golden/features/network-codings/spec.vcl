-- Tests networks whose inputs and outputs are not tensors of reals, and are
-- therefore converted by the `encoding` and `decoding` options. The type of each
-- option determines how many of the trailing dimensions it is applied to.

enum Colour = Red | Green | Blue

type Row = Tensor Colour [2]

isPositive : Tensor Real [1] -> Bool
isPositive y = y ! 0 > 0

-- The file has an input of shape [2, 3] and an output of shape [4, 1].
network f:
  batchDimensions = 0
  input row:
    type = Row
    encoding = oneHot
  output flags:
    type = Tensor Bool [4]
    decoding = isPositive

-- Only some of the inputs and outputs have codings.
network g:
  input colour:
    type = Colour
    encoding = ordinal
  input x:
    type = Real
  output flag:
    type = Bool
    decoding = isPositive
  output y:
    type = Tensor Real [2]

type Image = Tensor Real [28, 28]

rowSum : {n : Nat} -> Tensor Real [n] -> Real
rowSum row = reduceAdd row

rowSums : Image -> Tensor Real [28]
rowSums image = foreach i . rowSum (image ! i)

anyPositive : Tensor Real [3] -> Tensor Bool [2]
anyPositive v = [v ! 0 > 0 or v ! 1 > 0, v ! 2 > 0]

-- The images are encoded one at a time, giving an input of shape [10, 28], and
-- the output is decoded as a whole, giving an output of shape [3].
network perImage:
  input images:
    type = Tensor Real [10, 28, 28]
    encoding = rowSums
  output flags:
    type = Tensor Bool [2]
    decoding = anyPositive

-- The number of dimensions is known even though their sizes are not, and so the
-- encoding is applied to each row, giving an input of shape [10, 28].
network perRow:
  input images:
    type = Tensor Real [10, 28, 28]
    encoding = rowSum
  output y:
    type = Real

-- Lambdas are applied to each element unless their bodies or type annotations
-- say otherwise, giving inputs of shapes [10, 28, 28] and [10, 28].
network lambdas:
  input scaled:
    type = Tensor Real [10, 28, 28]
    encoding = \v -> v / 255
  input first:
    type = Tensor Real [10, 28, 28]
    encoding = \(row : Tensor Real [28]) -> row ! 0
  output y:
    type = Real

property allFlags:
  type = Bool
  definition = forall (c : Colour) . f [c, Red] ! 0

property someFlag:
  type = Bool
  definition = forall (c : Colour) . (g { colour = c, x = 0 }).flag
