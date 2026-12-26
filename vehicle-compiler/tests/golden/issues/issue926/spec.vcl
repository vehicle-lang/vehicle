type NormalisedImage = Tensor Real [1, 1]

normalise : NormalisedImage -> NormalisedImage
normalise x = foreach c . foreach h . x ! c ! h

network classifier:
  input x:
    type = NormalisedImage
  output y:
    type = Tensor Real [6]

property oppositeFaces:
  type = Bool
  definition = forall perturbation .
    [[0]] <= perturbation <= [[1]] => classifier (normalise perturbation) ! 0 > 0
