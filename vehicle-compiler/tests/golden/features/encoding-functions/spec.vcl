-- Tests the standard library's encodings of finite types as tensors of reals.
-- Applying them to an enum also tests that the copies of standard library
-- declarations specialised to instances declared in the specification come
-- after those instances.

enum Colour = Red | Green | Blue

@network
f : Tensor Real [3] -> Tensor Real [1]

@property
encodings : Bool
encodings =
  oneHot Green == [0, 1, 0] and
  ordinal Blue == 2 and
  ordinal True == 1 and
  ordinal (2 : Index 4) == 2

@property
perturbedGreen : Bool
perturbedGreen = forall (x : Real) . 0 <= x <= 1 => f (oneHot Green + [x, 0, 0]) ! 0 >= ordinal Blue

@property
allColours : Bool
allColours = forall (c : Colour) . f (oneHot c) ! 0 >= ordinal c
