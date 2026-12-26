-- Only property `p2` is compiled

add1 : Real -> Real
add1 x = x + 1

network f:
  input x:
    type = Real
  output y:
    type = Real

property p1:
  type = Bool
  definition = forall x . 0 < x < 1 => f x >= add1 0

network g:
  input x:
    type = Real
  output y:
    type = Real

property p2:
  type = Bool
  definition = forall x . 0 < x < 1 => g x >= 0
