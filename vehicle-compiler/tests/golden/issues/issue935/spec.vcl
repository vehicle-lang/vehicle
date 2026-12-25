type UnnormalisedImage = Tensor Real [2, 3]

network classifier:
  input x:
    type = UnnormalisedImage
  output y:
    type = Real

boundedByEpsilon : UnnormalisedImage -> Bool
boundedByEpsilon x = forall c h . 0 <= x ! c ! h <= 1

property robust:
  type = Bool
  definition = forall x . boundedByEpsilon x => classifier x > 0
