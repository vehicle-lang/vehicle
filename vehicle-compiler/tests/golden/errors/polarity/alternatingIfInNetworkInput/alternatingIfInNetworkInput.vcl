-- A quantifier in the condition of an `if` in the input of a network occurs
-- both positively and negatively once the `if` is lifted out of the equality
-- between the input variable of the network and its value.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists x . 0 <= x <= 1 and f [if (exists y . 0 <= y <= 1 and f [y] ! 0 > x) then 1 else 0] ! 0 > 0
