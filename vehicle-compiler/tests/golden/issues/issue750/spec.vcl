network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property trivial:
  type = Bool
  definition = exists x . f x <= f x

property trivialSemantic1:
  type = Bool
  definition = exists x y . f x <= f y and x == y

network g:
  input x:
    type = Real
  output y:
    type = Real

property trivialSemantic2:
  type = Bool
  definition = exists x . g (x + 2) >= g (2 + x)
