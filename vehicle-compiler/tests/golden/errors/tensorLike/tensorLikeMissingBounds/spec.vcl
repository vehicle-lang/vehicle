tensor record Pair:
  a : Real
  b : Real
  supports = [Addition]

minBound : Pair
minBound = { a = 0, b = 0 }

network f:
  input x:
    type = Pair
  output y:
    type = Pair

property p:
  type = Bool
  definition = forall x . (minBound + minBound) <= x => (f x).a > x.a
