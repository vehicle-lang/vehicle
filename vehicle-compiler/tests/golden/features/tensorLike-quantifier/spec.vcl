tensor record Pair:
  a : Real
  b : Real

minBound : Pair
minBound = { a = 0, b = 0 }

maxBound : Pair
maxBound = { a = 10, b = 10 }

network f:
  input x:
    type = Pair
  output y:
    type = Pair

property p:
  type = Bool
  definition = forall x . minBound <= x <= maxBound => (f x).a > x.a

property parallel:
  type = Bool
  definition = (forall x . minBound <= x <= maxBound => (f x).a > 0) and (exists y . minBound <= y <= maxBound and (f y).b >= 5)
