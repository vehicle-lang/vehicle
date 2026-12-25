-- Tests quantifiers over tensors of finite types, i.e. of Bools, indices and
-- enums. They are expanded into quantifiers over the rows of the tensors, and
-- eventually into finite conjunctions or disjunctions.

enum Colour = Red | Green | Blue

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [3]

property boolTensor:
  type = Bool
  definition = forall x . 0 <= x <= 1 =>
    forall (bs : Tensor Bool [2]) . bs ! 0 and not bs ! 1 => f [x] ! 0 >= 0

property indexTensor:
  type = Bool
  definition = forall x . 0 <= x <= 1 =>
    forall (is : Tensor (Index 3) [2]) . f [x] ! (is ! 0) >= f [x] ! (is ! 1)

property enumTensor:
  type = Bool
  definition = forall x . 0 <= x <= 1 =>
    exists (cs : Tensor Colour [2]) . f [x] ! toIndex (cs ! 0) >= f [x] ! toIndex (cs ! 1)
