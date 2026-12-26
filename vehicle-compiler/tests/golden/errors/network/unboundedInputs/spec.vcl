-- Tests that an error is reported for every network application whose input
-- cannot be bounded, and that the fix refers to the user's quantified variables.

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

network g:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x y . 0 <= x ! 0 <= 1 => f x ! 0 <= g (y + y) ! 0
