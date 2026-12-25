-- Regression test: numeric literals should be accepted as the exponent of `^`.

tensor record Position:
  x : Real
  y : Real
  z : Real
  supports = [Addition]

euclideanNorm : Position -> Real
euclideanNorm p = (p.x^2 + p.y^2 + p.z^2)^0.5

-- `^` is right associative and binds tighter than negation, and its exponent
-- may be negated, i.e. this is `- (2 ^ (3 ^ 2)) + 2 ^ (- 1)`.
power : Real
power = - 2 ^ 3 ^ 2 + 2 ^ -1

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

property bounded:
  type = Bool
  definition = forall v . 0 <= v ! 0 <= 1 => (f v ^ 2) ! 0 <= 1

property lowerBounded:
  type = Bool
  definition = forall v . f v ! 0 >= power
