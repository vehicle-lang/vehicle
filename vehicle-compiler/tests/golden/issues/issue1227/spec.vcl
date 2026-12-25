robustAround : Real -> Bool
robustAround image = forall perturbation . (0 <= image - perturbation) => True

dataset trainingImages:
  type = Vector Real 1

property robust:
  type = Vector Bool 1
  definition = foreach i . robustAround (trainingImages ! i)
